module fortfont_style
    !! Faces a family does not have, made from its regular outlines as FreeType
    !! and cairo make them: slanted by a shear of 0.2 (fontconfig's synthetic
    !! italic), made heavier by moving the outline outwards
    !! (FT_GlyphSlot_Embolden, 1/24 of the em). Coordinates are 26.6.
    use iso_fortran_env, only: int8, int64, dp => real64
    use fortfont_tt_outlines, only: tt_vertex_t, TT_VMOVE, TT_VCURVE, TT_VCUBIC
    implicit none
    private
    public :: style_outline, style_bitmap

    integer(int64), parameter :: ONE = 65536 ! 16.16
    integer(int64), parameter :: SHEAR = 13107 ! 0.2
    integer(int64), parameter :: WEIGHT = 2730 ! 1/24

contains

    subroutine style_outline(v, nv, em, embolden, slant)
        !! Slants, then emboldens, an outline of a font of `em` (26.6) per em.
        type(tt_vertex_t), intent(inout) :: v(:)
        integer, intent(in) :: nv
        integer(int64), intent(in) :: em
        logical, intent(in) :: embolden, slant
        ! The points as the font has them. Vertices hold a contour's start
        ! twice, and points the font only implies between two control points:
        ! those follow their neighbours and must not be moved as corners.
        integer(int64) :: p(2, 3 * nv + 1)
        integer :: at(3, nv) ! point of each vertex's end and controls, 0 if implied
        integer :: ends(nv), n, nc, k, first, last
        n = 0
        nc = 0
        at = 0
        first = 1
        do while (first <= nv)
            last = first
            do while (last < nv)
                if (v(last + 1)%vtype == TT_VMOVE) exit
                last = last + 1
            end do
            call collect(first, last)
            first = last + 1
        end do
        if (slant) p(1, :n) = p(1, :n) + mul(p(2, :n), SHEAR)
        if (embolden) call move_outwards(p, ends(:nc), em * WEIGHT / ONE)
        do k = 1, nv
            if (at(2, k) > 0) then
                v(k)%cx = int(p(1, at(2, k)))
                v(k)%cy = int(p(2, at(2, k)))
            end if
            if (at(3, k) > 0) then
                v(k)%cx1 = int(p(1, at(3, k)))
                v(k)%cy1 = int(p(2, at(3, k)))
            end if
            if (at(1, k) > 0) then
                v(k)%x = int(p(1, at(1, k)))
                v(k)%y = int(p(2, at(1, k)))
            end if
        end do
        first = 1
        do k = 1, nv ! the implied points, between the moved control points
            if (v(k)%vtype == TT_VMOVE) first = k
            if (at(1, k) > 0) cycle
            last = k + 1
            if (v(k)%vtype == TT_VMOVE) then
                last = k ! the contour's last curve ends here
                do while (last < nv)
                    if (v(last + 1)%vtype == TT_VMOVE) exit
                    last = last + 1
                end do
                v(k)%x = (v(last)%cx + v(k + 1)%cx) / 2
                v(k)%y = (v(last)%cy + v(k + 1)%cy) / 2
                cycle
            end if
            if (last <= nv) then
                if (v(last)%vtype == TT_VMOVE) last = first
            else
                last = first
            end if
            if (last == first) then
                v(k)%x = v(first)%x
                v(k)%y = v(first)%y
            else
                v(k)%x = (v(k)%cx + v(last)%cx) / 2
                v(k)%y = (v(k)%cy + v(last)%cy) / 2
            end if
        end do
    contains
        subroutine collect(a, b)
            !! The points of the contour of vertices a (its move) to b.
            integer, intent(in) :: a, b
            integer :: j, begin
            logical :: closed
            if (b == a) return
            closed = v(b)%x == v(a)%x .and. v(b)%y == v(a)%y
            begin = n
            if (.not. closed .or. .not. implied(b, a + 1)) then
                call add(v(a)%x, v(a)%y, at(1, a))
            end if
            do j = a + 1, b
                if (v(j)%vtype >= TT_VCURVE) call add(v(j)%cx, v(j)%cy, at(2, j))
                if (v(j)%vtype == TT_VCUBIC) call add(v(j)%cx1, v(j)%cy1, at(3, j))
                if (j == b .and. closed) then
                    at(1, j) = at(1, a)
                else if (j == b) then
                    call add(v(j)%x, v(j)%y, at(1, j))
                else if (.not. implied(j, j + 1)) then
                    call add(v(j)%x, v(j)%y, at(1, j))
                end if
            end do
            if (n == begin) return
            nc = nc + 1
            ends(nc) = n
        end subroutine collect

        logical function implied(j, next)
            !! Vertex j ends halfway between its control point and the next one's
            !! (up to the rounding of the scaled coordinates).
            integer, intent(in) :: j, next
            implied = v(j)%vtype == TT_VCURVE .and. v(next)%vtype == TT_VCURVE
            if (implied) implied = abs(2 * v(j)%x - v(j)%cx - v(next)%cx) <= 3 .and. &
                abs(2 * v(j)%y - v(j)%cy - v(next)%cy) <= 3
        end function implied

        subroutine add(x, y, index)
            integer, intent(in) :: x, y
            integer, intent(out) :: index
            n = n + 1
            p(:, n) = [int(x, int64), int(y, int64)]
            index = n
        end subroutine add
    end subroutine style_outline

    subroutine move_outwards(p, ends, strength)
        !! FT_Outline_EmboldenXY: every point moves along the bisector of its
        !! two edges, less where an edge is shorter than the move, and all of
        !! them by half the strength, so that the glyph grows right and up.
        integer(int64), intent(inout) :: p(:, :)
        integer, intent(in) :: ends(:)
        integer(int64), intent(in) :: strength
        integer(int64) :: half, in(2), out(2), anchor(2), shift(2), d, q, l, l_in, l_out, l_anchor
        integer(int64) :: area
        integer :: c, first, last, i, j, k
        logical :: clockwise ! filled to the right of the outline, as TrueType has it
        half = strength / 2
        if (half == 0) return
        area = 0
        first = 1
        do c = 1, size(ends)
            last = ends(c)
            j = last
            do i = first, last
                area = area + (p(2, i) - p(2, j)) * (p(1, i) + p(1, j))
                j = i
            end do
            first = last + 1
        end do
        if (area == 0) return
        clockwise = area < 0
        first = 1
        do c = 1, size(ends)
            last = ends(c)
            in = 0
            anchor = 0
            l_in = 0
            l_anchor = 0
            ! j runs through the points, i follows when points are moved, k is
            ! the first moved one, where the contour is complete.
            i = last
            j = first
            k = 0
            do while (j /= i .and. i /= k)
                if (j /= k) then
                    call direction(p(:, j) - p(:, i), out, l_out)
                    if (l_out == 0) then
                        j = after(j)
                        cycle
                    end if
                else
                    out = anchor
                    l_out = l_anchor
                end if
                if (l_in /= 0) then
                    if (k == 0) then
                        k = i
                        anchor = in
                        l_anchor = l_in
                    end if
                    d = mul(in(1), out(1)) + mul(in(2), out(2))
                    shift = 0
                    if (d > -61440) then ! a turn of less than about 160 degrees
                        d = d + ONE
                        shift = [in(2) + out(2), in(1) + out(1)]
                        q = mul(out(1), in(2)) - mul(out(2), in(1))
                        if (clockwise) then
                            shift(1) = -shift(1)
                            q = -q
                        else
                            shift(2) = -shift(2)
                        end if
                        l = min(l_in, l_out)
                        if (mul(half, q) <= mul(l, d)) then
                            shift = mul_div(shift, half, d)
                        else
                            shift = mul_div(shift, l, q)
                        end if
                    end if
                    do while (i /= j)
                        p(:, i) = p(:, i) + half + shift
                        i = after(i)
                    end do
                else
                    i = j
                end if
                in = out
                l_in = l_out
                j = after(j)
            end do
            first = last + 1
        end do
    contains
        integer function after(m)
            integer, intent(in) :: m
            after = merge(m + 1, first, m < last)
        end function after
    end subroutine move_outwards

    subroutine direction(d, unit, length)
        integer(int64), intent(in) :: d(2)
        integer(int64), intent(out) :: unit(2), length
        real(dp) :: l
        l = sqrt(real(d(1), dp)**2 + real(d(2), dp)**2)
        length = nint(l, int64)
        unit = 0
        if (length > 0) unit = nint(real(d, dp) / l * ONE, int64)
    end subroutine direction

    elemental integer(int64) function mul(a, b)
        !! a * b / 65536, halves away from zero (FT_MulFix).
        integer(int64), intent(in) :: a, b
        mul = sign((abs(a * b) + ONE / 2) / ONE, a * b)
    end function mul

    elemental integer(int64) function mul_div(a, b, c)
        !! a * b / c, halves away from zero (FT_MulDiv).
        integer(int64), intent(in) :: a, b, c
        mul_div = sign((abs(a * b) + abs(c) / 2) / abs(c), a * b)
        if (c < 0) mul_div = -mul_div
    end function mul_div

    subroutine style_bitmap(alpha, left, top, size, embolden, slant)
        !! The same for a glyph of an embedded bitmap, in whole pixels.
        integer(int8), allocatable, intent(inout) :: alpha(:, :)
        integer, intent(inout) :: left
        integer, intent(in) :: top, size
        logical, intent(in) :: embolden, slant
        integer(int8), allocatable :: out(:, :)
        integer :: w, h, y, k, lean, least, most, thick
        w = ubound(alpha, 1)
        h = ubound(alpha, 2)
        if (w == 0 .or. h == 0) return
        least = 0
        most = 0
        if (slant) then
            least = floor((top - h) * 0.2)
            most = floor((top - 1) * 0.2)
        end if
        thick = merge(max(1, size / 24), 0, embolden)
        allocate (out(w + most - least + thick, h), source=0_int8)
        do y = 1, h
            lean = 0
            if (slant) lean = floor((top - y) * 0.2) - least
            do k = 0, thick
                out(lean + k + 1:lean + k + w, y) = &
                    heavier(out(lean + k + 1:lean + k + w, y), alpha(:, y))
            end do
        end do
        left = left + least
        call move_alloc(out, alpha)
    end subroutine style_bitmap

    elemental integer(int8) function heavier(a, b)
        integer(int8), intent(in) :: a, b
        heavier = merge(a, b, iand(int(a), 255) >= iand(int(b), 255))
    end function heavier

end module fortfont_style
