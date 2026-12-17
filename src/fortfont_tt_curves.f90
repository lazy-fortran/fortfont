module fortfont_tt_curves
    !! TrueType glyph outline curve tessellation.
    !! Converts quadratic/cubic Bezier curves from glyph outlines into flat
    !! line segments suitable for rasterization. Fortran port of
    !! stbtt_FlattenCurves and related functions from stb_truetype.h
    !! lines 3547-3693.
    use fortfont_tt_outlines, only: tt_vertex_t, TT_VMOVE, TT_VLINE, TT_VCURVE, TT_VCUBIC
    use, intrinsic :: iso_fortran_env, only: dp => real64, int64
    implicit none

    private
    public :: tt_point_t, tt_flatten_curves

    integer, parameter :: MAX_RECURSION_DEPTH = 16

    type :: tt_point_t
        real(dp) :: x
        real(dp) :: y
    end type tt_point_t

contains

    recursive subroutine tesselate_quadratic(fill, points, num_points, &
            x0, y0, x1, y1, x2, y2, flatness_sq, depth)
        !! Subdivide a quadratic Bezier curve until flat enough.
        !! Port of stbtt__tesselate_curve (stb_truetype.h lines 3555-3572).
        !! When fill is false, only counts points without writing.
        logical, intent(in) :: fill
        type(tt_point_t), intent(inout) :: points(:)
        integer, intent(inout) :: num_points
        real(dp), intent(in) :: x0, y0, x1, y1, x2, y2, flatness_sq
        integer, intent(in) :: depth
        real(dp) :: mx, my, dx, dy

        mx = (x0 + 2.0_dp * x1 + x2) / 4.0_dp
        my = (y0 + 2.0_dp * y1 + y2) / 4.0_dp
        dx = (x0 + x2) / 2.0_dp - mx
        dy = (y0 + y2) / 2.0_dp - my

        if (depth > MAX_RECURSION_DEPTH) return

        if (dx * dx + dy * dy > flatness_sq) then
            call tesselate_quadratic(fill, points, num_points, &
                x0, y0, (x0 + x1) / 2.0_dp, (y0 + y1) / 2.0_dp, &
                mx, my, flatness_sq, depth + 1)
            call tesselate_quadratic(fill, points, num_points, &
                mx, my, (x1 + x2) / 2.0_dp, (y1 + y2) / 2.0_dp, &
                x2, y2, flatness_sq, depth + 1)
        else
            num_points = num_points + 1
            if (fill) points(num_points) = tt_point_t(x2, y2)
        end if
    end subroutine tesselate_quadratic

    recursive subroutine tesselate_cubic(fill, points, num_points, &
            x0, y0, x1, y1, x2, y2, x3, y3, flatness_sq, depth)
        !! Subdivide a cubic Bezier curve until flat enough.
        !! Port of stbtt__tesselate_cubic (stb_truetype.h lines 3575-3614).
        !! When fill is false, only counts points without writing.
        logical, intent(in) :: fill
        type(tt_point_t), intent(inout) :: points(:)
        integer, intent(inout) :: num_points
        real(dp), intent(in) :: x0, y0, x1, y1, x2, y2, x3, y3, flatness_sq
        integer, intent(in) :: depth
        real(dp) :: dx0, dy0, dx1, dy1, dx2, dy2, dx, dy
        real(dp) :: longlen, shortlen
        real(dp) :: x01, y01, x12, y12, x23, y23, xa, ya, xb, yb, mx, my

        if (depth > MAX_RECURSION_DEPTH) return

        dx0 = x1 - x0; dy0 = y1 - y0
        dx1 = x2 - x1; dy1 = y2 - y1
        dx2 = x3 - x2; dy2 = y3 - y2
        dx = x3 - x0; dy = y3 - y0

        longlen = sqrt(dx0 * dx0 + dy0 * dy0) &
            + sqrt(dx1 * dx1 + dy1 * dy1) &
            + sqrt(dx2 * dx2 + dy2 * dy2)
        shortlen = sqrt(dx * dx + dy * dy)

        if (longlen * longlen - shortlen * shortlen > flatness_sq) then
            x01 = (x0 + x1) / 2.0_dp; y01 = (y0 + y1) / 2.0_dp
            x12 = (x1 + x2) / 2.0_dp; y12 = (y1 + y2) / 2.0_dp
            x23 = (x2 + x3) / 2.0_dp; y23 = (y2 + y3) / 2.0_dp
            xa = (x01 + x12) / 2.0_dp; ya = (y01 + y12) / 2.0_dp
            xb = (x12 + x23) / 2.0_dp; yb = (y12 + y23) / 2.0_dp
            mx = (xa + xb) / 2.0_dp; my = (ya + yb) / 2.0_dp

            call tesselate_cubic(fill, points, num_points, &
                x0, y0, x01, y01, xa, ya, mx, my, flatness_sq, depth + 1)
            call tesselate_cubic(fill, points, num_points, &
                mx, my, xb, yb, x23, y23, x3, y3, flatness_sq, depth + 1)
        else
            num_points = num_points + 1
            if (fill) points(num_points) = tt_point_t(x3, y3)
        end if
    end subroutine tesselate_cubic

    subroutine tesselate_cubic_ft(fill, points, num_points, &
            x0, y0, x1, y1, x2, y2, x3, y3, half_pixel, depth)
        !! A cubic Bezier halved as FreeType's smooth rasteriser halves it
        !! (ftgrays.c, gray_render_cubic and gray_split_cubic): in integers of
        !! a quarter of the outline's unit, rounding down, until the control
        !! points lie within half a pixel of the chord's trisection points.
        logical, intent(in) :: fill
        type(tt_point_t), intent(inout) :: points(:)
        integer, intent(inout) :: num_points
        real(dp), intent(in) :: x0, y0, x1, y1, x2, y2, x3, y3, half_pixel
        integer, intent(in) :: depth
        integer(int64) :: ax(0:3 * MAX_RECURSION_DEPTH + 6), ay(0:3 * MAX_RECURSION_DEPTH + 6), lim
        integer :: top
        ! arc(0) is the end, arc(3) the start, as in FreeType's stack
        ax(0:3) = [nint(4 * x3, int64), nint(4 * x2, int64), nint(4 * x1, int64), nint(4 * x0, int64)]
        ay(0:3) = [nint(4 * y3, int64), nint(4 * y2, int64), nint(4 * y1, int64), nint(4 * y0, int64)]
        lim = nint(4 * half_pixel, int64)
        top = 0
        do
            if (top < 3 * (MAX_RECURSION_DEPTH - depth) .and. &
                (abs(2 * ax(top) - 3 * ax(top + 1) + ax(top + 3)) > lim .or. &
                abs(2 * ay(top) - 3 * ay(top + 1) + ay(top + 3)) > lim .or. &
                abs(ax(top) - 3 * ax(top + 2) + 2 * ax(top + 3)) > lim .or. &
                abs(ay(top) - 3 * ay(top + 2) + 2 * ay(top + 3)) > lim)) then
                call split(ax, top)
                call split(ay, top)
                top = top + 3
                cycle
            end if
            num_points = num_points + 1
            if (fill) points(num_points) = tt_point_t(real(ax(top), dp) / 4, real(ay(top), dp) / 4)
            if (top == 0) exit
            top = top - 3
        end do
    contains
        subroutine split(b, k)
            integer(int64), intent(inout) :: b(0:)
            integer, intent(in) :: k
            integer(int64) :: a, bb, c
            b(k + 6) = b(k + 3)
            a = b(k) + b(k + 1)
            bb = b(k + 1) + b(k + 2)
            c = b(k + 2) + b(k + 3)
            b(k + 5) = shifta(c, 1)
            c = c + bb
            b(k + 4) = shifta(c, 2)
            b(k + 1) = shifta(a, 1)
            a = a + bb
            b(k + 2) = shifta(a, 2)
            b(k + 3) = shifta(a + c, 3)
        end subroutine split
    end subroutine tesselate_cubic_ft

    subroutine tt_flatten_curves(vertices, num_verts, objspace_flatness, &
            points, contour_lengths, num_contours)
        !! Convert glyph vertex array to flattened point arrays with contour info.
        !! Uses a two-pass algorithm: pass 1 counts points, pass 2 fills them.
        !! Port of stbtt_FlattenCurves (stb_truetype.h lines 3618-3693).
        type(tt_vertex_t), intent(in) :: vertices(:)
        integer, intent(in) :: num_verts
        real(dp), intent(in) :: objspace_flatness
        type(tt_point_t), allocatable, intent(out) :: points(:)
        integer, allocatable, intent(out) :: contour_lengths(:)
        integer, intent(out) :: num_contours

        type(tt_point_t) :: dummy_points(1)
        real(dp) :: flatness_sq, x, y
        integer :: i, n, start, num_points, pass
        logical :: fill

        num_contours = 0
        flatness_sq = objspace_flatness * objspace_flatness

        ! Count contours (number of VMOVE vertices)
        do i = 1, num_verts
            if (vertices(i)%vtype == TT_VMOVE) num_contours = num_contours + 1
        end do

        if (num_contours == 0) return

        allocate(contour_lengths(num_contours))

        ! Two passes: first count points, then allocate and fill
        do pass = 1, 2
            fill = (pass == 2)
            if (pass == 2) allocate(points(num_points))
            num_points = 0
            n = 0
            start = 0
            x = 0.0_dp
            y = 0.0_dp

            do i = 1, num_verts
                select case (vertices(i)%vtype)
                case (TT_VMOVE)
                    if (n > 0) contour_lengths(n) = num_points - start
                    n = n + 1
                    start = num_points
                    x = real(vertices(i)%x, dp)
                    y = real(vertices(i)%y, dp)
                    num_points = num_points + 1
                    if (fill) points(num_points) = tt_point_t(x, y)

                case (TT_VLINE)
                    x = real(vertices(i)%x, dp)
                    y = real(vertices(i)%y, dp)
                    num_points = num_points + 1
                    if (fill) points(num_points) = tt_point_t(x, y)

                case (TT_VCURVE)
                    if (fill) then
                        call tesselate_quadratic(.true., points, num_points, &
                            x, y, &
                            real(vertices(i)%cx, dp), &
                            real(vertices(i)%cy, dp), &
                            real(vertices(i)%x, dp), &
                            real(vertices(i)%y, dp), &
                            flatness_sq, 0)
                    else
                        call tesselate_quadratic(.false., dummy_points, &
                            num_points, x, y, &
                            real(vertices(i)%cx, dp), &
                            real(vertices(i)%cy, dp), &
                            real(vertices(i)%x, dp), &
                            real(vertices(i)%y, dp), &
                            flatness_sq, 0)
                    end if
                    x = real(vertices(i)%x, dp)
                    y = real(vertices(i)%y, dp)

                case (TT_VCUBIC)
                    ! objspace_flatness is a sixteenth of a pixel
                    if (fill) then
                        call tesselate_cubic_ft(.true., points, num_points, x, y, &
                            real(vertices(i)%cx, dp), real(vertices(i)%cy, dp), &
                            real(vertices(i)%cx1, dp), real(vertices(i)%cy1, dp), &
                            real(vertices(i)%x, dp), real(vertices(i)%y, dp), 8.0_dp * objspace_flatness, 0)
                    else
                        call tesselate_cubic_ft(.false., dummy_points, num_points, x, y, &
                            real(vertices(i)%cx, dp), real(vertices(i)%cy, dp), &
                            real(vertices(i)%cx1, dp), real(vertices(i)%cy1, dp), &
                            real(vertices(i)%x, dp), real(vertices(i)%y, dp), 8.0_dp * objspace_flatness, 0)
                    end if
                    x = real(vertices(i)%x, dp)
                    y = real(vertices(i)%y, dp)

                end select
            end do

            ! Close last contour
            if (n > 0) contour_lengths(n) = num_points - start
        end do
    end subroutine tt_flatten_curves

end module fortfont_tt_curves
