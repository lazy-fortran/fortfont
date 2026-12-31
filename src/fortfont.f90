module fortfont
    !! Fonts in Fortran: sfnt outlines and embedded bitmaps rendered at a pixel
    !! size, with FreeType's metric rounding (26.6 fixed point), so layouts
    !! measured against FreeType keep their positions.
    use iso_fortran_env, only: int8, int64, dp => real64
    use fortfont_files, only: file_bytes, memory_bytes
    use fortfont_sfnt, only: sfnt_t, sbit_t, sfnt_open, sfnt_glyph, sfnt_advance, &
        sfnt_faces, sfnt_bitmap, sfnt_kerning
    use fortfont_tt_outlines, only: tt_vertex_t, tt_get_glyph_shape
    use fortfont_cff, only: cff_t, cff_open, cff_glyph_shape
    use fortfont_tt_hint, only: hinter_t, hinter_setup, hinter_size, hinter_glyph
    use fortfont_style, only: style_outline, style_bitmap
    use fortfont_tt_curves, only: tt_point_t, tt_flatten_curves
    use fortfont_tt_rasterizer, only: tt_rasterize
    use fortfont_tt_binary, only: tt_byte, tt_short, tt_ushort
    use fortfont_tt_metrics, only: tt_get_glyf_offset, tt_get_glyph_box
    use fortfont_math, only: math_part_t, math_has, math_constant, math_italics_correction, &
        math_top_accent, math_extended_shape, math_kern, math_variants, math_assembly, &
        math_min_overlap
    use fortimg, only: image_t, png_decode, image_convert, IMG_OK
    use fortfont_ligatures, only: gsub_ligate
    implicit none
    private
    public :: font_t, glyph_t, font_open, font_open_file, font_set_size, font_set_char_size, &
        font_set_hinting, font_set_style, &
        font_has, &
        font_glyph, font_advance, font_advance26, font_glyph_box, font_kerning, font_kerning_units, &
        font_faces_in_file
    public :: sfnt_t
    ! glyph indices, for the unencoded glyphs math fonts stretch with
    public :: font_glyph_index, font_sequence_glyph, font_glyph_at, font_advance_units, font_glyph_extents
    public :: math_part_t, font_has_math, font_math_constant, font_math_italics_correction, &
        font_math_top_accent, font_math_extended_shape, font_math_kern, font_math_variants, &
        font_math_assembly, font_math_min_overlap

    type :: glyph_t
        !! A rendered glyph: coverage (or colour) and metrics in whole pixels.
        !! `top` is the distance from the baseline up to the first row.
        integer :: width = 0, height = 0, left = 0, top = 0, advance = 0
        logical :: colour = .false.
        integer(int8), allocatable :: alpha(:, :) ! (width, height), coverage 0..255
        integer(int8), allocatable :: rgba(:, :, :) ! (4, width, height) for colour glyphs
    end type glyph_t

    type :: font_t
        type(sfnt_t) :: sfnt
        integer :: size = 0 ! pixels per em
        integer :: size26 = 0 ! the same as asked for, 26.6
        integer :: strike = 0 ! embedded bitmap strike in use, 0 for outlines
        integer :: ascent = 0, descent = 0, height = 0, line_skip = 0
        integer :: depth = 0 ! below the baseline, in whole pixels
        integer(int64) :: x_scale = 0, y_scale = 0 ! 16.16, as FreeType's size metrics
        !! The font's own hinting instructions run (font_set_hinting).
        logical :: hinted = .false.
        !! CFF outlines placed by their stems and zones (font_set_hinting).
        logical :: hinted_cff = .false.
        !! Glyphs made heavier or slanted (font_set_style).
        logical :: embolden = .false., slant = .false.
        type(hinter_t) :: hinter
        type(cff_t) :: cff        ! OpenType fonts with CFF outlines
    end type font_t

contains

    integer function font_faces_in_file(data) result(n)
        integer(int8), intent(in) :: data(:)
        n = sfnt_faces(data)
    end function font_faces_in_file

    logical function font_open(font, data, pixels, face) result(ok)
        !! A font from the bytes of a font file at `pixels` per em. One copy of
        !! them stays until the program ends.
        type(font_t), intent(out) :: font
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: pixels
        integer, intent(in), optional :: face
        integer(int8), pointer, contiguous :: bytes(:)
        call memory_bytes(data, bytes)
        ok = open_bytes(font, bytes, pixels, face)
    end function font_open

    logical function font_open_file(font, path, pixels, face) result(ok)
        !! A font of a file at `pixels` per em. The file stays mapped until the
        !! program ends, once for all fonts opened from it. It may be replaced
        !! meanwhile, but not cut off.
        type(font_t), intent(out) :: font
        character(*), intent(in) :: path
        integer, intent(in) :: pixels
        integer, intent(in), optional :: face
        integer(int8), pointer, contiguous :: bytes(:)
        ok = file_bytes(path, bytes)
        if (ok) ok = open_bytes(font, bytes, pixels, face)
    end function font_open_file

    logical function open_bytes(font, bytes, pixels, face) result(ok)
        type(font_t), intent(inout) :: font
        integer(int8), pointer, contiguous, intent(in) :: bytes(:)
        integer, intent(in) :: pixels
        integer, intent(in), optional :: face
        ok = sfnt_open(font%sfnt, bytes, face)
        if (ok .and. font%sfnt%cff > 0) then
            call cff_open(font%sfnt%data, font%sfnt%cff, font%cff)
            font%sfnt%outlines = font%cff%ok
        end if
        if (ok) call font_set_size(font, pixels)
    end function open_bytes

    subroutine font_set_hinting(font, on)
        !! Outline glyphs hinted by the font's own TrueType instructions, as
        !! FreeType's default interpreter runs them for grey-scale text (the
        !! desktop's text): vertically fitted to the pixel grid, horizontally
        !! exact. Fonts that FreeType auto-hints instead (no fpgm, at most 7
        !! bytes of prep) stay unhinted. CFF outlines are fitted vertically by the
        !! stems and alignment zones they declare, as FreeType's CFF engine does.
        type(font_t), intent(inout) :: font
        logical, intent(in) :: on
        font%hinted = .false.
        font%hinted_cff = on .and. font%cff%ok
        if (.not. on .or. .not. font%sfnt%outlines .or. font%sfnt%glyf == 0) return
        call hinter_setup(font%hinter, font%sfnt%data, font%sfnt%start, font%sfnt%loca, &
            font%sfnt%glyf, font%sfnt%loc_format, font%sfnt%num_glyphs, font%sfnt%hmtx, &
            font%sfnt%num_hmetrics, font%sfnt%ascender, font%sfnt%descender)
        call hinter_size(font%hinter, font%size, font%y_scale)
        font%hinted = font%hinter%sized
    end subroutine font_set_hinting

    subroutine font_set_style(font, bold, italic)
        !! Bold or italic glyphs from a font of another face: what the font has
        !! not itself is made up, the weight below semibold and the slant.
        !! Advances stay those of the font.
        type(font_t), intent(inout) :: font
        logical, intent(in) :: bold, italic
        font%embolden = bold .and. font%sfnt%weight < 600
        font%slant = italic .and. .not. font%sfnt%italic
    end subroutine font_set_style

    subroutine font_set_size(font, pixels)
        !! Pixels per em. A bitmap-only font takes its nearest strike; an outline
        !! font takes a strike of exactly this size when it has one (as FreeType).
        type(font_t), intent(inout) :: font
        integer, intent(in) :: pixels
        call font_set_char_size(font, 64 * max(1, pixels))
    end subroutine font_set_size

    subroutine font_set_char_size(font, size26)
        !! The size per em in 26.6 pixels, as FT_Set_Char_Size takes it: bitmaps
        !! and TrueType fonts that ask for it (head flag 3) get whole pixels.
        type(font_t), intent(inout) :: font
        integer, intent(in) :: size26
        integer :: k, best
        integer(int64) :: upem, em
        font%size = max(1, (size26 + 32) / 64)
        font%size26 = max(1, size26)
        em = font%size26
        if (font%sfnt%glyf > 0) then
            if (btest(tt_ushort(font%sfnt%data, font%sfnt%head + 16), 3)) em = 64 * font%size
        end if
        font%strike = 0
        best = 0
        if (allocated(font%sfnt%strikes)) then
            do k = 1, size(font%sfnt%strikes)
                if (font%sfnt%strikes(k)%ppem == font%size) then
                    best = k
                    exit
                end if
                if (.not. font%sfnt%outlines) then
                    if (best == 0) then
                        best = k
                    else if (abs(font%sfnt%strikes(k)%ppem - font%size) < &
                            abs(font%sfnt%strikes(best)%ppem - font%size)) then
                        best = k
                    end if
                end if
            end do
        end if
        upem = max(1, font%sfnt%units_per_em)
        if (best > 0 .and. .not. font%sfnt%outlines) then
            font%strike = best
            associate (s => font%sfnt%strikes(best))
                font%ascent = s%ascender
                font%descent = s%descender
                font%depth = -s%descender
                font%height = s%ascender - s%descender
                font%line_skip = font%height
                font%x_scale = div_fix(int(s%ppem, int64) * 64, upem)
                font%y_scale = font%x_scale
            end associate
            return
        end if
        if (best > 0) font%strike = best
        ! FreeType: y_scale = FT_DivFix(ppem << 6, units_per_em), then the
        ! scaled metrics rounded up to whole pixels as SDL_ttf reads them.
        font%x_scale = div_fix(em, upem)
        font%y_scale = font%x_scale
        font%ascent = ceil26(mul_fix(int(font%sfnt%ascender, int64), font%y_scale))
        font%descent = ceil26(mul_fix(int(font%sfnt%descender, int64), font%y_scale))
        font%depth = ceil26(mul_fix(int(-font%sfnt%descender, int64), font%y_scale))
        font%height = ceil26(mul_fix(int(font%sfnt%ascender - font%sfnt%descender, int64), &
            font%y_scale))
        font%line_skip = ceil26(mul_fix(int(font%sfnt%ascender - font%sfnt%descender + &
            font%sfnt%line_gap, int64), font%y_scale))
        if (font%hinted) then
            call hinter_size(font%hinter, font%size, font%y_scale)
            font%hinted = font%hinter%sized
        end if
    end subroutine font_set_char_size

    logical function font_has(font, codepoint)
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        font_has = sfnt_glyph(font%sfnt, codepoint) > 0
    end function font_has

    integer function font_advance(font, codepoint) result(adv)
        !! The advance in whole pixels, rounded as hinted FreeType advances are.
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        type(sbit_t) :: sbit
        integer :: g, a, lsb
        g = sfnt_glyph(font%sfnt, codepoint)
        if (font%strike > 0 .and. .not. font%sfnt%outlines) then
            adv = 0
            if (sfnt_bitmap(font%sfnt, font%sfnt%strikes(font%strike), g, sbit)) adv = sbit%advance
            return
        end if
        call sfnt_advance(font%sfnt, g, a, lsb)
        adv = round26(mul_fix(int(a, int64), font%x_scale))
    end function font_advance

    integer function font_advance26(font, codepoint, fractional) result(adv)
        !! The advance in 26.6 fixed point. `fractional`: unrounded, as FreeType's
        !! fast advances give it for light hinting (FT_MulDiv of units and scale,
        !! rounded from 16.16 to 26.6 as HarfBuzz reads it); else the whole-pixel
        !! advance of hinted glyphs and bitmap strikes.
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        logical, intent(in) :: fractional
        integer :: a, lsb
        integer(int64) :: v
        if (.not. fractional .or. .not. font%sfnt%outlines .or. &
            (font%strike > 0 .and. .not. font%sfnt%outlines)) then
            adv = 64 * font_advance(font, codepoint)
            return
        end if
        call sfnt_advance(font%sfnt, sfnt_glyph(font%sfnt, codepoint), a, lsb)
        v = (int(a, int64) * font%x_scale + 32) / 64 ! 16.16 pixels
        adv = int((v + 512) / 1024) ! 26.6
    end function font_advance26

    subroutine font_glyph_box(font, codepoint, left, width)
        !! A glyph's ink: first column (from the pen) and width in pixels, as
        !! font_glyph renders it, without rendering.
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        integer, intent(out) :: left, width
        type(tt_vertex_t), allocatable :: v(:)
        type(sbit_t) :: sbit
        type(glyph_t) :: glyph
        integer :: g, nv, k, minx, maxx
        left = 0
        width = 0
        if (font%embolden .or. font%slant) then
            if (font_glyph(font, codepoint, glyph)) continue ! else the box of .notdef
            left = glyph%left
            width = glyph%width
            return
        end if
        g = sfnt_glyph(font%sfnt, codepoint)
        if (font%strike > 0) then
            if (sfnt_bitmap(font%sfnt, font%sfnt%strikes(font%strike), g, sbit)) then
                left = sbit%left
                width = sbit%width
                return
            end if
        end if
        if (.not. font%sfnt%outlines) return
        call glyph_shape(font, g, v, nv)
        if (nv <= 0) return
        minx = huge(1)
        maxx = -huge(1)
        do k = 1, nv
            minx = min(minx, int(mul_fix(int(v(k)%x, int64), font%x_scale)))
            maxx = max(maxx, int(mul_fix(int(v(k)%x, int64), font%x_scale)))
            if (v(k)%vtype >= 3) then
                minx = min(minx, int(mul_fix(int(v(k)%cx, int64), font%x_scale)))
                maxx = max(maxx, int(mul_fix(int(v(k)%cx, int64), font%x_scale)))
            end if
            if (v(k)%vtype == 4) then
                minx = min(minx, int(mul_fix(int(v(k)%cx1, int64), font%x_scale)))
                maxx = max(maxx, int(mul_fix(int(v(k)%cx1, int64), font%x_scale)))
            end if
        end do
        left = int(floor_div(int(minx, int64), 64_int64))
        width = max(0, int(floor_div(int(maxx, int64) + 63, 64_int64)) - left)
    end subroutine font_glyph_box

    integer function font_kerning(font, left, right) result(k)
        !! Kerning between two code points in whole pixels (kern table).
        type(font_t), intent(in) :: font
        integer, intent(in) :: left, right
        integer :: a, b
        a = sfnt_glyph(font%sfnt, left)
        b = sfnt_glyph(font%sfnt, right)
        k = round26(mul_fix(int(sfnt_kerning(font%sfnt, a, b), int64), font%x_scale))
    end function font_kerning

    integer function font_kerning_units(font, left, right) result(k)
        !! Kerning between two code points in font units (kern table), for
        !! callers that scale it to fractional sizes.
        type(font_t), intent(in) :: font
        integer, intent(in) :: left, right
        k = sfnt_kerning(font%sfnt, sfnt_glyph(font%sfnt, left), sfnt_glyph(font%sfnt, right))
    end function font_kerning_units

    logical function font_glyph(font, codepoint, glyph) result(found)
        !! The rendered glyph of a code point; false when the font lacks it
        !! (glyph is then the font's .notdef glyph).
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        type(glyph_t), intent(out) :: glyph
        integer :: g
        g = sfnt_glyph(font%sfnt, codepoint)
        found = g > 0
        if (font%strike > 0) then
            if (bitmap_glyph(font, g, glyph)) return
        end if
        if (font%sfnt%outlines) call outline_glyph(font, g, glyph)
    end function font_glyph

    integer function font_glyph_index(font, codepoint) result(g)
        !! The glyph index of a code point, 0 (.notdef) when the font lacks it.
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoint
        g = sfnt_glyph(font%sfnt, codepoint)
    end function font_glyph_index

    integer function font_sequence_glyph(font, codepoints) result(g)
        !! The one glyph a font draws several code points with, such as a flag
        !! or a joined emoji; 0 if it has none for them. Variation selectors
        !! the font does not know are left out.
        type(font_t), intent(in) :: font
        integer, intent(in) :: codepoints(:)
        integer :: glyphs(size(codepoints)), k, n
        n = 0
        do k = 1, size(codepoints)
            g = sfnt_glyph(font%sfnt, codepoints(k))
            if (g == 0) then
                if (codepoints(k) >= int(z'FE00') .and. codepoints(k) <= int(z'FE0F')) cycle
                return
            end if
            n = n + 1
            glyphs(n) = g
        end do
        call gsub_ligate(font%sfnt%data, font%sfnt%gsub, glyphs, n)
        g = 0
        if (n == 1) g = glyphs(1)
    end function font_sequence_glyph

    integer function font_advance_units(font, g) result(adv)
        !! The advance of glyph index g in font units.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        integer :: lsb
        call sfnt_advance(font%sfnt, g, adv, lsb)
    end function font_advance_units

    subroutine font_glyph_extents(font, g, x0, y0, x1, y1)
        !! The ink box of glyph index g in font units, y up: the glyf header's
        !! box, or the outline's points with their control points for CFF, as
        !! HarfBuzz gives extents; zero for an empty glyph.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        integer, intent(out) :: x0, y0, x1, y1
        type(tt_vertex_t), allocatable :: v(:)
        integer :: nv, k
        logical :: found
        x0 = 0; y0 = 0; x1 = 0; y1 = 0
        if (font%sfnt%glyf > 0) then
            call tt_get_glyph_box(font%sfnt%data, font%sfnt%loca, font%sfnt%glyf, &
                font%sfnt%loc_format, font%sfnt%num_glyphs, g, x0, y0, x1, y1, found)
            if (.not. found) then
                x0 = 0; y0 = 0; x1 = 0; y1 = 0
            end if
            return
        end if
        if (.not. font%sfnt%outlines) return
        call glyph_shape(font, g, v, nv)
        if (nv <= 0) return
        x0 = huge(1); y0 = huge(1); x1 = -huge(1); y1 = -huge(1)
        do k = 1, nv
            call grow(v(k)%x, v(k)%y)
            if (v(k)%vtype >= 3) call grow(v(k)%cx, v(k)%cy)
            if (v(k)%vtype == 4) call grow(v(k)%cx1, v(k)%cy1)
        end do
    contains
        subroutine grow(x, y)
            integer, intent(in) :: x, y
            x0 = min(x0, x); x1 = max(x1, x)
            y0 = min(y0, y); y1 = max(y1, y)
        end subroutine grow
    end subroutine font_glyph_extents

    logical function font_glyph_at(font, g, glyph) result(found)
        !! The rendered glyph of glyph index g, as font_glyph renders code points.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        type(glyph_t), intent(out) :: glyph
        found = g > 0 .and. g < font%sfnt%num_glyphs
        if (.not. found) return
        if (font%strike > 0) then
            if (bitmap_glyph(font, g, glyph)) return
        end if
        if (font%sfnt%outlines) call outline_glyph(font, g, glyph)
    end function font_glyph_at

    logical function font_has_math(font)
        !! The font has a MATH table: it can set formulas.
        type(font_t), intent(in) :: font
        font_has_math = math_has(font%sfnt%data, font%sfnt%math)
    end function font_has_math

    integer function font_math_constant(font, which) result(v)
        !! A MATH constant (MATH_AXIS_HEIGHT, ...) in font units; the three
        !! *_PERCENT_* constants in percent.
        type(font_t), intent(in) :: font
        integer, intent(in) :: which
        v = math_constant(font%sfnt%data, font%sfnt%math, which)
    end function font_math_constant

    integer function font_math_italics_correction(font, g) result(v)
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        v = math_italics_correction(font%sfnt%data, font%sfnt%math, g)
    end function font_math_italics_correction

    integer function font_math_top_accent(font, g) result(v)
        !! Where an accent over glyph g attaches, font units from its origin:
        !! the font's position, else half the advance (as HarfBuzz).
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        logical :: found
        v = math_top_accent(font%sfnt%data, font%sfnt%math, g, found)
        if (.not. found) v = font_advance_units(font, g) / 2
    end function font_math_top_accent

    logical function font_math_extended_shape(font, g)
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        font_math_extended_shape = math_extended_shape(font%sfnt%data, font%sfnt%math, g)
    end function font_math_extended_shape

    integer function font_math_kern(font, g, corner, height) result(v)
        !! The cut-in kern of glyph g at a corner (MATH_KERN_TOP_RIGHT, ...)
        !! for a script at `height`, font units.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g, corner, height
        v = math_kern(font%sfnt%data, font%sfnt%math, g, corner, height)
    end function font_math_kern

    integer function font_math_min_overlap(font) result(v)
        type(font_t), intent(in) :: font
        v = math_min_overlap(font%sfnt%data, font%sfnt%math)
    end function font_math_min_overlap

    subroutine font_math_variants(font, g, horizontal, glyphs, advances)
        !! The size variants of glyph g, smallest first, with their heights
        !! (widths when horizontal) in font units.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        logical, intent(in) :: horizontal
        integer, allocatable, intent(out) :: glyphs(:), advances(:)
        call math_variants(font%sfnt%data, font%sfnt%math, g, horizontal, glyphs, advances)
    end subroutine font_math_variants

    subroutine font_math_assembly(font, g, horizontal, parts, italics)
        !! The parts that build glyph g at any size, bottom (left) first.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        logical, intent(in) :: horizontal
        type(math_part_t), allocatable, intent(out) :: parts(:)
        integer, intent(out) :: italics
        call math_assembly(font%sfnt%data, font%sfnt%math, g, horizontal, parts, italics)
    end subroutine font_math_assembly

    logical function bitmap_glyph(font, g, glyph) result(ok)
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        type(glyph_t), intent(inout) :: glyph
        type(sbit_t) :: sbit
        type(image_t) :: img
        integer :: status
        real(dp) :: f
        ok = sfnt_bitmap(font%sfnt, font%sfnt%strikes(font%strike), g, sbit)
        if (.not. ok) return
        if (.not. sbit%colour) then
            glyph%width = sbit%width
            glyph%height = sbit%height
            glyph%left = sbit%left
            glyph%top = sbit%top
            glyph%advance = sbit%advance
            if (allocated(sbit%alpha)) then
                call move_alloc(sbit%alpha, glyph%alpha)
            else
                allocate (glyph%alpha(0, 0))
            end if
            if (font%embolden .or. font%slant) then
                call style_bitmap(glyph%alpha, glyph%left, glyph%top, font%size, font%embolden, &
                    font%slant)
                glyph%width = size(glyph%alpha, 1)
            end if
            return
        end if
        call png_decode(sbit%png, img, status)
        ok = status == IMG_OK
        if (.not. ok) return
        call image_convert(img, 4)
        ! Colour strikes come in one size: scale the picture to the font size.
        f = font%size26 / (64.0_dp * max(1, font%sfnt%strikes(font%strike)%ppem))
        glyph%colour = .true.
        glyph%left = floor(sbit%left * f)
        glyph%top = ceiling(sbit%top * f)
        glyph%width = max(1, ceiling((sbit%left + img%width) * f) - glyph%left)
        glyph%height = max(1, glyph%top - floor((sbit%top - img%height) * f))
        glyph%advance = nint(sbit%advance * f)
        glyph%rgba = scaled_picture(img%pixels, f, glyph%left / f - sbit%left, &
            sbit%top - glyph%top / f, glyph%width, glyph%height)
    end function bitmap_glyph

    function scaled_picture(pixels, f, x0, y0, w, h) result(out)
        !! A straight RGBA picture times f, as w x h pixels from the
        !! point (x0, y0) of the picture on: every pixel is the mean of the area
        !! it covers, clear outside the picture, so that edges keep their places.
        integer(int8), intent(in) :: pixels(:, :, :)
        real(dp), intent(in) :: f, x0, y0
        integer, intent(in) :: w, h
        integer(int8) :: out(4, w, h)
        real(dp) :: sum4(4), wx, wy, alpha, x, y
        integer :: i, j, k, l
        do j = 1, h
            y = y0 + (j - 1) / f
            do i = 1, w
                x = x0 + (i - 1) / f
                sum4 = 0.0_dp
                do l = max(1, floor(y) + 1), min(size(pixels, 3), ceiling(y + 1 / f))
                    wy = min(real(l, dp), y + 1 / f) - max(real(l - 1, dp), y)
                    do k = max(1, floor(x) + 1), min(size(pixels, 2), ceiling(x + 1 / f))
                        wx = min(real(k, dp), x + 1 / f) - max(real(k - 1, dp), x)
                        alpha = wx * wy * iand(int(pixels(4, k, l)), 255)
                        sum4(1:3) = sum4(1:3) + alpha * iand(int(pixels(1:3, k, l)), 255)
                        sum4(4) = sum4(4) + alpha
                    end do
                end do
                if (sum4(4) > 0.0_dp) sum4(1:3) = sum4(1:3) / sum4(4)
                sum4(4) = sum4(4) * f * f
                out(:, i, j) = int(min(255, nint(sum4)), int8)
            end do
        end do
    end function scaled_picture

    subroutine outline_glyph(font, g, glyph)
        !! The outline scaled to 26.6 fixed point as FreeType scales it, its box
        !! rounded out to whole pixels, filled with exact area coverage
        !! (stb_truetype's rasteriser) after flattening curves to 1/16 pixel.
        !! Glyphs flagged as overlapping are filled at four times the size and
        !! averaged, as FreeType's smooth renderer does.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        type(glyph_t), intent(inout) :: glyph
        type(tt_vertex_t), allocatable :: v(:)
        type(tt_point_t), allocatable :: pts(:)
        integer, allocatable :: wcount(:)
        integer :: nv, nw, a, lsb, k, x0, y0, x1, y1, minx, maxx, miny, maxy
        integer(int8), allocatable :: buf(:), big(:)
        real(dp), parameter :: S = 1.0_dp / 64
        integer, parameter :: OS = 4
        integer :: x, y, i, j, cover
        logical :: hinted
        call sfnt_advance(font%sfnt, g, a, lsb)
        glyph%advance = round26(mul_fix(int(a, int64), font%x_scale))
        hinted = .false.
        if (font%hinted) call hinter_glyph(font%hinter, g, font%x_scale, v, nv, hinted)
        if (font%hinted_cff) then
            call cff_glyph_shape(font%sfnt%data, font%cff, g, v, nv, font%y_scale)
        else if (.not. hinted) then
            call glyph_shape(font, g, v, nv)
            do k = 1, nv
                v(k)%x = int(mul_fix(int(v(k)%x, int64), font%x_scale))
                v(k)%y = int(mul_fix(int(v(k)%y, int64), font%y_scale))
                v(k)%cx = int(mul_fix(int(v(k)%cx, int64), font%x_scale))
                v(k)%cy = int(mul_fix(int(v(k)%cy, int64), font%y_scale))
                v(k)%cx1 = int(mul_fix(int(v(k)%cx1, int64), font%x_scale))
                v(k)%cy1 = int(mul_fix(int(v(k)%cy1, int64), font%y_scale))
            end do
        end if
        allocate (glyph%alpha(0, 0))
        if (nv <= 0) return
        if (font%embolden .or. font%slant) call style_outline(v, nv, &
            mul_fix(int(font%sfnt%units_per_em, int64), font%y_scale), font%embolden, font%slant)
        ! The control box: on-curve points and the control points of curves.
        minx = huge(1)
        maxx = -huge(1)
        miny = huge(1)
        maxy = -huge(1)
        do k = 1, nv
            minx = min(minx, v(k)%x)
            maxx = max(maxx, v(k)%x)
            miny = min(miny, v(k)%y)
            maxy = max(maxy, v(k)%y)
            if (v(k)%vtype >= 3) then
                minx = min(minx, v(k)%cx)
                maxx = max(maxx, v(k)%cx)
                miny = min(miny, v(k)%cy)
                maxy = max(maxy, v(k)%cy)
            end if
            if (v(k)%vtype == 4) then
                minx = min(minx, v(k)%cx1)
                maxx = max(maxx, v(k)%cx1)
                miny = min(miny, v(k)%cy1)
                maxy = max(maxy, v(k)%cy1)
            end if
        end do
        x0 = int(floor_div(int(minx, int64), 64_int64))
        x1 = int(floor_div(int(maxx, int64) + 63, 64_int64))
        y0 = int(floor_div(int(-maxy, int64), 64_int64))
        y1 = int(floor_div(int(-miny, int64) + 63, 64_int64))
        glyph%width = max(0, x1 - x0)
        glyph%height = max(0, y1 - y0)
        glyph%left = x0
        glyph%top = -y0
        if (glyph%width == 0 .or. glyph%height == 0) return
        allocate (buf(glyph%width * glyph%height))
        buf = 0
        if (glyph_overlaps(font, g, 0)) then
            call tt_flatten_curves(v, nv, 64.0_dp / 16 / OS, pts, wcount, nw)
            allocate (big(OS * OS * glyph%width * glyph%height))
            big = 0
            call tt_rasterize(big, OS * glyph%width, OS * glyph%height, OS * glyph%width, pts, &
                wcount, nw, OS * S, OS * S, 0.0_dp, 0.0_dp, OS * x0, OS * y0, .true.)
            ! Each subpixel adds its coverage in 1/16, the total clamped to 255.
            do y = 0, glyph%height - 1
                do x = 0, glyph%width - 1
                    cover = 0
                    do j = 0, OS - 1
                        do i = 0, OS - 1
                            cover = cover + (iand(int(big((OS * y + j) * OS * glyph%width + &
                                OS * x + i + 1)), 255) + OS * OS / 2) / (OS * OS)
                        end do
                    end do
                    buf(y * glyph%width + x + 1) = int(min(cover, 255) - merge(256, 0, &
                        min(cover, 255) > 127), int8)
                end do
            end do
        else
            call tt_flatten_curves(v, nv, 64.0_dp / 16, pts, wcount, nw)
            call tt_rasterize(buf, glyph%width, glyph%height, glyph%width, pts, wcount, nw, S, S, &
                0.0_dp, 0.0_dp, x0, y0, .true.)
        end if
        deallocate (glyph%alpha)
        glyph%alpha = reshape(buf, [glyph%width, glyph%height])
    end subroutine outline_glyph

    subroutine glyph_shape(font, g, v, nv)
        !! The outline of glyph g in font units, from glyf or CFF.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g
        type(tt_vertex_t), allocatable, intent(out) :: v(:)
        integer, intent(out) :: nv
        if (font%sfnt%glyf == 0 .and. font%cff%ok) then
            call cff_glyph_shape(font%sfnt%data, font%cff, g, v, nv)
        else
            call tt_get_glyph_shape(font%sfnt%data, font%sfnt%loca, font%sfnt%glyf, &
                font%sfnt%loc_format, font%sfnt%num_glyphs, g, v, nv)
        end if
    end subroutine glyph_shape

    recursive logical function glyph_overlaps(font, g, depth) result(yes)
        !! FreeType's FT_OUTLINE_OVERLAP: the first point of a simple glyph, or
        !! of any simple component, flagged OVERLAP_SIMPLE, or the first
        !! component of a composite flagged OVERLAP_COMPOUND.
        type(font_t), intent(in) :: font
        integer, intent(in) :: g, depth
        integer :: off, nc, p, flags
        logical :: first
        yes = .false.
        if (depth > 8 .or. font%sfnt%glyf == 0) return
        off = tt_get_glyf_offset(font%sfnt%data, font%sfnt%loca, font%sfnt%glyf, &
            font%sfnt%loc_format, font%sfnt%num_glyphs, g)
        if (off < 0) return
        nc = tt_short(font%sfnt%data, off)
        if (nc > 0) then
            p = off + 10 + 2 * nc
            yes = iand(tt_byte(font%sfnt%data, p + 2 + tt_ushort(font%sfnt%data, p)), 64) /= 0
        else if (nc < 0) then
            p = off + 10
            first = .true.
            do
                flags = tt_ushort(font%sfnt%data, p)
                if (first .and. iand(flags, 1024) /= 0) yes = .true.
                first = .false.
                if (glyph_overlaps(font, tt_ushort(font%sfnt%data, p + 2), depth + 1)) yes = .true.
                p = p + 4 + merge(4, 2, iand(flags, 1) /= 0)
                if (iand(flags, 8) /= 0) then
                    p = p + 2
                else if (iand(flags, 64) /= 0) then
                    p = p + 4
                else if (iand(flags, 128) /= 0) then
                    p = p + 8
                end if
                if (iand(flags, 32) == 0) exit
            end do
        end if
    end function glyph_overlaps

    ! --- FreeType's fixed-point arithmetic ----------------------------------

    pure integer(int64) function div_fix(a, b)
        !! FT_DivFix: (a << 16) / b, rounded.
        integer(int64), intent(in) :: a, b
        div_fix = (a * 65536 + b / 2) / b
    end function div_fix

    pure integer(int64) function mul_fix(a, b)
        !! FT_MulFix: (a * b) >> 16, rounded half away from zero.
        integer(int64), intent(in) :: a, b
        integer(int64) :: p
        p = abs(a) * abs(b)
        mul_fix = (p + 32768) / 65536
        if ((a < 0) .neqv. (b < 0)) mul_fix = -mul_fix
    end function mul_fix

    pure integer function ceil26(v)
        !! FT_CEIL: a 26.6 value rounded up to whole pixels.
        integer(int64), intent(in) :: v
        ceil26 = int(floor_div(v + 63, 64_int64))
    end function ceil26

    pure integer function round26(v)
        !! FT_PIX_ROUND: a 26.6 value to the nearest whole pixel.
        integer(int64), intent(in) :: v
        round26 = int(floor_div(v + 32, 64_int64))
    end function round26

    pure integer(int64) function floor_div(a, b)
        integer(int64), intent(in) :: a, b
        floor_div = (a - modulo(a, b)) / b
    end function floor_div

end module fortfont
