program test_sequences
    !! Glyphs for sequences of code points against HarfBuzz, with Noto Color
    !! Emoji where installed: every pair of regional indicators, every emoji
    !! with every skin tone, keycaps and people joined with objects.
    use iso_fortran_env, only: int8
    use fortfont, only: font_t, font_open, font_sequence_glyph
    use harfbuzz_reference, only: harfbuzz_open, hb_t, hb_load, hb_sequence
    implicit none
    character(*), parameter :: PATHS(2) = [character(56) :: &
        "/usr/share/fonts/noto/NotoColorEmoji.ttf", &
        "/usr/share/fonts/truetype/noto/NotoColorEmoji.ttf"]
    integer, parameter :: ZWJ = int(z'200D'), VS16 = int(z'FE0F'), TONE = int(z'1F3FB')
    integer, parameter :: PEOPLE(3) = [int(z'1F468'), int(z'1F469'), int(z'1F9D1')]
    integer, parameter :: THINGS(10) = [int(z'1F4BB'), int(z'1F680'), int(z'1F33E'), int(z'2695'), &
        int(z'2708'), int(z'1F9B0'), int(z'1F468'), int(z'1F467'), int(z'2764'), int(z'41')]
    type(font_t) :: font
    type(hb_t), target :: reference
    integer(int8), allocatable :: data(:)
    integer :: failures, joined, no_flag, k, i, j, u, n
    logical :: exists
    if (.not. harfbuzz_open()) error stop "the reference HarfBuzz (libharfbuzz.so.0) is missing"
    failures = 0
    joined = 0
    do k = 1, size(PATHS)
        inquire (file=trim(PATHS(k)), exist=exists, size=n)
        if (.not. exists) cycle
        allocate (data(n))
        open (newunit=u, file=trim(PATHS(k)), access="stream", status="old", action="read")
        read (u) data
        close (u)
        if (.not. font_open(font, data, 109)) error stop "the emoji font does not open"
        call hb_load(reference, data)
        ! No country is AA: the font's picture of an unknown flag stands for no glyph.
        no_flag = hb_sequence(reference, [int(z'1F1E6'), int(z'1F1E6')])
        do i = 0, 25
            do j = 0, 25
                call compare([int(z'1F1E6') + i, int(z'1F1E6') + j])
            end do
        end do
        do i = int(z'1F300'), int(z'1FAFF')
            do j = 0, 4
                call compare([i, TONE + j])
            end do
        end do
        do i = iachar("#"), iachar("9")
            call compare([i, VS16, int(z'20E3')])
            call compare([i, int(z'20E3')])
        end do
        do i = 1, size(PEOPLE)
            do j = 1, size(THINGS)
                call compare([PEOPLE(i), ZWJ, THINGS(j)])
                call compare([PEOPLE(i), TONE + 2, ZWJ, THINGS(j)])
                if (THINGS(j) < int(z'2600') .or. THINGS(j) > int(z'27BF')) cycle
                call compare([PEOPLE(i), ZWJ, THINGS(j), VS16])
                call compare([PEOPLE(i), TONE + 2, ZWJ, THINGS(j), VS16])
            end do
            call compare([PEOPLE(i), ZWJ, PEOPLE(2), ZWJ, int(z'1F467'), ZWJ, int(z'1F466')])
            call compare([PEOPLE(i), ZWJ, int(z'2764'), VS16, ZWJ, PEOPLE(1)])
        end do
        call compare([int(z'2764'), VS16])
        call compare([int(z'1F3F3'), VS16, ZWJ, int(z'1F308')])
        if (joined < 500) error stop "too few sequences have a glyph of their own"
        deallocate (data)
    end do
    if (failures > 0) error stop "glyphs of sequences differ from HarfBuzz's"
    print '(i0, a)', joined, " sequences drawn with one glyph, as by HarfBuzz"

contains

    subroutine compare(codepoints)
        integer, intent(in) :: codepoints(:)
        integer :: ours, theirs
        ours = font_sequence_glyph(font, codepoints)
        theirs = hb_sequence(reference, codepoints)
        if (theirs == no_flag) theirs = 0
        if (theirs > 0) joined = joined + 1
        if (ours == theirs) return
        failures = failures + 1
        if (failures <= 10) print '(a, 2i7, a, *(1x, z0))', "FAIL: glyphs ", ours, theirs, " of", codepoints
    end subroutine compare

end program test_sequences
