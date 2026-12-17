module fortfont_math
    !! The OpenType MATH table: the constants, per-glyph values and glyph
    !! variants that place formulas in a math font. All values are in font
    !! units except the three percentages. Glyphs are glyph indices.
    use iso_fortran_env, only: int8
    use fortfont_tt_binary, only: tt_ushort, tt_short
    implicit none
    private
    public :: math_part_t, math_has, math_constant, math_italics_correction, math_top_accent, &
        math_extended_shape, math_kern, math_variants, math_assembly, math_min_overlap

    ! Constants in table order, as HarfBuzz numbers them (hb_ot_math_constant_t)
    integer, parameter, public :: MATH_SCRIPT_PERCENT_SCALE_DOWN = 0, &
        MATH_SCRIPT_SCRIPT_PERCENT_SCALE_DOWN = 1, MATH_DELIMITED_SUB_FORMULA_MIN_HEIGHT = 2, &
        MATH_DISPLAY_OPERATOR_MIN_HEIGHT = 3, MATH_MATH_LEADING = 4, MATH_AXIS_HEIGHT = 5, &
        MATH_ACCENT_BASE_HEIGHT = 6, MATH_FLATTENED_ACCENT_BASE_HEIGHT = 7, &
        MATH_SUBSCRIPT_SHIFT_DOWN = 8, MATH_SUBSCRIPT_TOP_MAX = 9, &
        MATH_SUBSCRIPT_BASELINE_DROP_MIN = 10, MATH_SUPERSCRIPT_SHIFT_UP = 11, &
        MATH_SUPERSCRIPT_SHIFT_UP_CRAMPED = 12, MATH_SUPERSCRIPT_BOTTOM_MIN = 13, &
        MATH_SUPERSCRIPT_BASELINE_DROP_MAX = 14, MATH_SUB_SUPERSCRIPT_GAP_MIN = 15, &
        MATH_SUPERSCRIPT_BOTTOM_MAX_WITH_SUBSCRIPT = 16, MATH_SPACE_AFTER_SCRIPT = 17, &
        MATH_UPPER_LIMIT_GAP_MIN = 18, MATH_UPPER_LIMIT_BASELINE_RISE_MIN = 19, &
        MATH_LOWER_LIMIT_GAP_MIN = 20, MATH_LOWER_LIMIT_BASELINE_DROP_MIN = 21, &
        MATH_STACK_TOP_SHIFT_UP = 22, MATH_STACK_TOP_DISPLAY_STYLE_SHIFT_UP = 23, &
        MATH_STACK_BOTTOM_SHIFT_DOWN = 24, MATH_STACK_BOTTOM_DISPLAY_STYLE_SHIFT_DOWN = 25, &
        MATH_STACK_GAP_MIN = 26, MATH_STACK_DISPLAY_STYLE_GAP_MIN = 27, &
        MATH_STRETCH_STACK_TOP_SHIFT_UP = 28, MATH_STRETCH_STACK_BOTTOM_SHIFT_DOWN = 29, &
        MATH_STRETCH_STACK_GAP_ABOVE_MIN = 30, MATH_STRETCH_STACK_GAP_BELOW_MIN = 31, &
        MATH_FRACTION_NUMERATOR_SHIFT_UP = 32, MATH_FRACTION_NUMERATOR_DISPLAY_STYLE_SHIFT_UP = 33, &
        MATH_FRACTION_DENOMINATOR_SHIFT_DOWN = 34, &
        MATH_FRACTION_DENOMINATOR_DISPLAY_STYLE_SHIFT_DOWN = 35, &
        MATH_FRACTION_NUMERATOR_GAP_MIN = 36, MATH_FRACTION_NUM_DISPLAY_STYLE_GAP_MIN = 37, &
        MATH_FRACTION_RULE_THICKNESS = 38, MATH_FRACTION_DENOMINATOR_GAP_MIN = 39, &
        MATH_FRACTION_DENOM_DISPLAY_STYLE_GAP_MIN = 40, MATH_SKEWED_FRACTION_HORIZONTAL_GAP = 41, &
        MATH_SKEWED_FRACTION_VERTICAL_GAP = 42, MATH_OVERBAR_VERTICAL_GAP = 43, &
        MATH_OVERBAR_RULE_THICKNESS = 44, MATH_OVERBAR_EXTRA_ASCENDER = 45, &
        MATH_UNDERBAR_VERTICAL_GAP = 46, MATH_UNDERBAR_RULE_THICKNESS = 47, &
        MATH_UNDERBAR_EXTRA_DESCENDER = 48, MATH_RADICAL_VERTICAL_GAP = 49, &
        MATH_RADICAL_DISPLAY_STYLE_VERTICAL_GAP = 50, MATH_RADICAL_RULE_THICKNESS = 51, &
        MATH_RADICAL_EXTRA_ASCENDER = 52, MATH_RADICAL_KERN_BEFORE_DEGREE = 53, &
        MATH_RADICAL_KERN_AFTER_DEGREE = 54, MATH_RADICAL_DEGREE_BOTTOM_RAISE_PERCENT = 55

    ! Corners of a glyph for cut-in kerning of scripts
    integer, parameter, public :: MATH_KERN_TOP_RIGHT = 0, MATH_KERN_TOP_LEFT = 1, &
        MATH_KERN_BOTTOM_RIGHT = 2, MATH_KERN_BOTTOM_LEFT = 3

    type :: math_part_t
        !! One piece of a stretched glyph, from its start (bottom or left).
        integer :: glyph = 0, start_connector = 0, end_connector = 0, full_advance = 0
        logical :: extender = .false.
    end type math_part_t

contains

    logical function math_has(data, math)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math
        math_has = math > 0
        if (math_has) math_has = tt_ushort(data, math) == 1
    end function math_has

    integer function math_constant(data, math, which) result(v)
        !! A MathConstants entry; 0 without a MATH table.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, which
        integer :: c
        v = 0
        if (.not. math_has(data, math) .or. which < 0 .or. which > 55) return
        c = math + tt_ushort(data, math + 4)
        select case (which)
        case (0, 1)
            v = tt_short(data, c + 2 * which)
        case (2, 3)
            v = tt_ushort(data, c + 2 * which)
        case (55)
            v = tt_short(data, c + 8 + 51 * 4)
        case default
            v = tt_short(data, c + 8 + 4 * (which - 4))
        end select
    end function math_constant

    integer function math_italics_correction(data, math, glyph) result(v)
        !! The italic correction of a glyph, 0 when it has none.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        logical :: found
        v = glyph_value(data, math, 0, glyph, found)
    end function math_italics_correction

    integer function math_top_accent(data, math, glyph, found) result(v)
        !! Where an accent over the glyph attaches, from its origin; not found
        !! when the font gives no position (HarfBuzz then takes half the advance).
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        logical, intent(out) :: found
        v = glyph_value(data, math, 2, glyph, found)
    end function math_top_accent

    logical function math_extended_shape(data, math, glyph) result(yes)
        !! The glyph is an extended shape: scripts attach to its ink, not its baseline.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        integer :: info, off
        yes = .false.
        info = glyph_info(data, math)
        if (info == 0) return
        off = tt_ushort(data, info + 4)
        if (off == 0) return
        yes = coverage(data, info + off, glyph) >= 0
    end function math_extended_shape

    integer function math_kern(data, math, glyph, corner, height) result(v)
        !! The cut-in kern at a corner of the glyph for a script at `height`
        !! (font units from the baseline): the value of the band holding it.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph, corner, height
        integer :: info, kinfo, k, rec, kern, n, i, lo, hi, mid
        v = 0
        info = glyph_info(data, math)
        if (info == 0 .or. corner < 0 .or. corner > 3) return
        if (tt_ushort(data, info + 6) == 0) return
        kinfo = info + tt_ushort(data, info + 6)
        k = coverage(data, kinfo + tt_ushort(data, kinfo), glyph)
        if (k < 0 .or. k >= tt_ushort(data, kinfo + 2)) return
        rec = kinfo + 4 + 8 * k
        if (tt_ushort(data, rec + 2 * corner) == 0) return
        kern = kinfo + tt_ushort(data, rec + 2 * corner)
        n = tt_ushort(data, kern)
        ! the band above the last correction height below `height`, as HarfBuzz
        lo = 0
        hi = n
        do while (lo < hi)
            mid = (lo + hi) / 2
            if (tt_short(data, kern + 2 + 4 * mid) < height) then
                lo = mid + 1
            else
                hi = mid
            end if
        end do
        i = lo
        v = tt_short(data, kern + 2 + 4 * n + 4 * i)
    end function math_kern

    integer function math_min_overlap(data, math) result(v)
        !! The least overlap of connected parts in a stretched glyph.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math
        v = 0
        if (.not. math_has(data, math)) return
        if (tt_ushort(data, math + 8) == 0) return
        v = tt_ushort(data, math + tt_ushort(data, math + 8))
    end function math_min_overlap

    subroutine math_variants(data, math, glyph, horizontal, glyphs, advances)
        !! The larger versions of a glyph, smallest first, with their heights
        !! (or widths when `horizontal`); the glyph itself is usually first.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        logical, intent(in) :: horizontal
        integer, allocatable, intent(out) :: glyphs(:), advances(:)
        integer :: c, n, k
        c = construction(data, math, glyph, horizontal)
        n = 0
        if (c > 0) n = tt_ushort(data, c + 2)
        allocate (glyphs(n), advances(n))
        do k = 1, n
            glyphs(k) = tt_ushort(data, c + 4 * k)
            advances(k) = tt_ushort(data, c + 4 * k + 2)
        end do
    end subroutine math_variants

    subroutine math_assembly(data, math, glyph, horizontal, parts, italics)
        !! The parts that build a glyph of any size, from bottom (or left)
        !! up, and the italic correction of the built glyph; no parts when
        !! the glyph has no assembly.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        logical, intent(in) :: horizontal
        type(math_part_t), allocatable, intent(out) :: parts(:)
        integer, intent(out) :: italics
        integer :: c, a, n, k, p
        italics = 0
        c = construction(data, math, glyph, horizontal)
        n = 0
        a = 0
        if (c > 0) then
            if (tt_ushort(data, c) > 0) then
                a = c + tt_ushort(data, c)
                n = tt_ushort(data, a + 4)
                italics = tt_short(data, a)
            end if
        end if
        allocate (parts(n))
        do k = 1, n
            p = a + 6 + 10 * (k - 1)
            parts(k)%glyph = tt_ushort(data, p)
            parts(k)%start_connector = tt_ushort(data, p + 2)
            parts(k)%end_connector = tt_ushort(data, p + 4)
            parts(k)%full_advance = tt_ushort(data, p + 6)
            parts(k)%extender = iand(tt_ushort(data, p + 8), 1) /= 0
        end do
    end subroutine math_assembly

    integer function construction(data, math, glyph, horizontal) result(c)
        !! The MathGlyphConstruction of a glyph, 0 when it has none.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, glyph
        logical, intent(in) :: horizontal
        integer :: v, cov, nvert, nhoriz, k
        c = 0
        if (.not. math_has(data, math)) return
        if (tt_ushort(data, math + 8) == 0) return
        v = math + tt_ushort(data, math + 8)
        nvert = tt_ushort(data, v + 6)
        nhoriz = tt_ushort(data, v + 8)
        if (horizontal) then
            cov = tt_ushort(data, v + 4)
        else
            cov = tt_ushort(data, v + 2)
        end if
        if (cov == 0) return
        k = coverage(data, v + cov, glyph)
        if (k < 0) return
        if (horizontal) then
            if (k >= nhoriz) return
            c = tt_ushort(data, v + 10 + 2 * nvert + 2 * k)
        else
            if (k >= nvert) return
            c = tt_ushort(data, v + 10 + 2 * k)
        end if
        if (c > 0) c = v + c
    end function construction

    integer function glyph_info(data, math) result(info)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math
        info = 0
        if (.not. math_has(data, math)) return
        if (tt_ushort(data, math + 6) == 0) return
        info = math + tt_ushort(data, math + 6)
    end function glyph_info

    integer function glyph_value(data, math, field, glyph, found) result(v)
        !! A MathValueRecord per covered glyph: italic corrections (field 0)
        !! or top accent attachments (field 2) of MathGlyphInfo.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: math, field, glyph
        logical, intent(out) :: found
        integer :: info, t, k
        v = 0
        found = .false.
        info = glyph_info(data, math)
        if (info == 0) return
        if (tt_ushort(data, info + field) == 0) return
        t = info + tt_ushort(data, info + field)
        k = coverage(data, t + tt_ushort(data, t), glyph)
        if (k < 0 .or. k >= tt_ushort(data, t + 2)) return
        v = tt_short(data, t + 4 + 4 * k)
        found = .true.
    end function glyph_value

    integer function coverage(data, table, glyph) result(k)
        !! The coverage index of a glyph (formats 1 and 2), -1 when not covered.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table, glyph
        integer :: n, lo, hi, mid, g, first, last
        k = -1
        n = tt_ushort(data, table + 2)
        lo = 0
        hi = n - 1
        select case (tt_ushort(data, table))
        case (1)
            do while (lo <= hi)
                mid = (lo + hi) / 2
                g = tt_ushort(data, table + 4 + 2 * mid)
                if (g == glyph) then
                    k = mid
                    return
                else if (g < glyph) then
                    lo = mid + 1
                else
                    hi = mid - 1
                end if
            end do
        case (2)
            do while (lo <= hi)
                mid = (lo + hi) / 2
                first = tt_ushort(data, table + 4 + 6 * mid)
                last = tt_ushort(data, table + 6 + 6 * mid)
                if (glyph < first) then
                    hi = mid - 1
                else if (glyph > last) then
                    lo = mid + 1
                else
                    k = tt_ushort(data, table + 8 + 6 * mid) + glyph - first
                    return
                end if
            end do
        end select
    end function coverage

end module fortfont_math
