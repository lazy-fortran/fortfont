program test_math
    !! The MATH tables of the installed math fonts read by fortfont and by
    !! HarfBuzz (opened at run time): equal constants, and for every glyph
    !! equal italic corrections, accent attachments, extended shapes, cut-in
    !! kerns, size variants, assemblies and ink boxes.
    use iso_fortran_env, only: int8
    use fortfont
    use fortfont_math, only: MATH_AXIS_HEIGHT, MATH_FRACTION_RULE_THICKNESS
    use harfbuzz_reference
    implicit none
    ! Latin Modern Math has CFF outlines, the others TrueType
    character(*), parameter :: MATH_FONTS(5) = [character(80) :: &
        "/usr/share/texmf-dist/fonts/opentype/public/lm-math/latinmodern-math.otf", &
        "/usr/share/texmf/fonts/opentype/public/lm-math/latinmodern-math.otf", &
        "/usr/share/fonts/noto/NotoSansMath-Regular.ttf", &
        "/usr/share/fonts/truetype/noto/NotoSansMath-Regular.ttf", &
        "/usr/share/fonts/TTF/DejaVuMathTeXGyre.ttf"]
    integer :: failures, checked, k, found
    logical :: exists

    failures = 0
    checked = 0
    found = 0
    if (.not. harfbuzz_open()) error stop "the reference HarfBuzz (libharfbuzz.so.0) is missing"
    call check_plain_font()
    do k = 1, size(MATH_FONTS)
        inquire (file=trim(MATH_FONTS(k)), exist=exists)
        if (.not. exists) cycle
        found = found + 1
        call compare(trim(MATH_FONTS(k)))
    end do
    call check(found >= 1, "a math font is installed (Latin Modern Math, Noto Sans Math or DejaVu Math)")
    write (*, '(a, i0, a, i0, a)') "math: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        if (failures <= 40) write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine check_plain_font()
        !! A font without a MATH table has no math data.
        type(font_t) :: font
        integer, allocatable :: glyphs(:), advances(:)
        if (.not. font_open_file(font, "/usr/share/fonts/TTF/DejaVuSansMono.ttf", 16)) then
            if (.not. font_open_file(font, "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf", 16)) return
        end if
        call font_math_variants(font, font_glyph_index(font, 40), .false., glyphs, advances)
        call check(.not. font_has_math(font) .and. font_math_constant(font, MATH_AXIS_HEIGHT) == 0 &
            .and. size(glyphs) == 0, "DejaVu Sans Mono has no MATH table")
    end subroutine check_plain_font

    subroutine compare(path)
        character(*), intent(in) :: path
        type(font_t) :: font
        type(hb_t) :: hb
        integer(int8), allocatable :: data(:)
        integer :: c, g, corner, height, it1, it2, n, j, a(4), b(4)
        integer, allocatable :: g1(:), a1(:), g2(:), a2(:)
        type(math_part_t), allocatable :: p1(:)
        type(hb_part_t), allocatable :: p2(:)
        logical :: horizontal, same
        character(16) :: tag

        data = read_file(path)
        call check(font_open(font, data, 16), path // ": opens")
        call hb_load(hb, data)
        call check(font_has_math(font), path // ": has a MATH table")
        call check(font_math_constant(font, MATH_FRACTION_RULE_THICKNESS) > 0, &
            path // ": fraction rule thickness")
        do c = 0, 55
            write (tag, '(i0)') c
            call check(font_math_constant(font, c) == hb_constant(hb, c), &
                path // ": constant " // trim(tag))
        end do
        call check(font_math_min_overlap(font) == hb_overlap(hb, .false.), path // ": overlap")
        call check(font_glyph_index(font, int(z'222B')) == hb_glyph(hb, int(z'222B')), &
            path // ": glyph of the integral sign")
        do g = 0, font%sfnt%num_glyphs - 1
            write (tag, '(a, i0)') " glyph ", g
            call check(font_math_italics_correction(font, g) == hb_italics(hb, g), &
                path // tag // " italic correction")
            call check(font_math_top_accent(font, g) == hb_top_accent(hb, g), &
                path // tag // " top accent")
            call check(font_math_extended_shape(font, g) .eqv. hb_extended(hb, g), &
                path // tag // " extended shape")
            do corner = 0, 3
                do height = -600, 1200, 150
                    call check(font_math_kern(font, g, corner, height) == &
                        hb_kern(hb, g, corner, height), path // tag // " kern")
                end do
            end do
            do j = 1, 2
                horizontal = j == 2
                call font_math_variants(font, g, horizontal, g1, a1)
                call hb_variants(hb, g, horizontal, g2, a2)
                same = size(g1) == size(g2)
                if (same) same = all(g1 == g2) .and. all(a1 == a2)
                call check(same, path // tag // " variants")
                call font_math_assembly(font, g, horizontal, p1, it1)
                call hb_assembly(hb, g, horizontal, p2, it2)
                n = size(p1)
                same = n == size(p2) .and. it1 == it2
                if (same) same = all(p1%glyph == p2%glyph) .and. &
                    all(p1%start_connector == p2%start_connector) .and. &
                    all(p1%end_connector == p2%end_connector) .and. &
                    all(p1%full_advance == p2%full_advance) .and. &
                    all(p1%extender .eqv. iand(p2%flags, 1) /= 0)
                call check(same, path // tag // " assembly")
            end do
            call font_glyph_extents(font, g, a(1), a(2), a(3), a(4))
            call hb_extents(hb, g, b(1), b(2), b(3), b(4))
            call check(all(a == b), path // tag // " extents")
        end do
    end subroutine compare

    function read_file(path) result(data)
        character(*), intent(in) :: path
        integer(int8), allocatable :: data(:)
        integer :: u, n
        open (newunit=u, file=path, access="stream", form="unformatted", status="old", action="read")
        inquire (unit=u, size=n)
        allocate (data(n))
        read (u) data
        close (u)
    end function read_file

end program test_math
