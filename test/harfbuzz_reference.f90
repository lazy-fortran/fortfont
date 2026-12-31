module harfbuzz_reference
    !! HarfBuzz, opened at run time, as the reference of the MATH table tests.
    !! A font made with hb_font_create has its scale at the units per em, so
    !! every position is in font units.
    use iso_c_binding
    use iso_fortran_env, only: int8
    implicit none
    private
    public :: harfbuzz_open, hb_t, hb_load, hb_glyph, hb_constant, hb_italics, hb_top_accent, &
        hb_extended, hb_kern, hb_variants, hb_assembly, hb_overlap, hb_extents, hb_part_t, &
        hb_sequence

    integer(c_int), parameter :: DIR_LTR = 4, DIR_TTB = 6

    type :: hb_t
        type(c_ptr) :: face = c_null_ptr, font = c_null_ptr
        integer(int8), allocatable :: data(:)
    end type hb_t

    type, bind(C) :: hb_variant_c
        integer(c_int32_t) :: glyph, advance
    end type hb_variant_c

    type, bind(C) :: hb_part_t
        integer(c_int32_t) :: glyph, start_connector, end_connector, full_advance, flags
    end type hb_part_t

    type, bind(C) :: hb_extents_c
        integer(c_int32_t) :: x_bearing, y_bearing, width, height
    end type hb_extents_c

    abstract interface
        type(c_ptr) function fn_blob(data, length, mode, user, destroy) bind(C)
            import :: c_ptr, c_int, c_funptr
            type(c_ptr), value :: data, user
            integer(c_int), value :: length, mode
            type(c_funptr), value :: destroy
        end function
        type(c_ptr) function fn_face(blob, index) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: blob
            integer(c_int), value :: index
        end function
        type(c_ptr) function fn_font(face) bind(C)
            import :: c_ptr
            type(c_ptr), value :: face
        end function
        integer(c_int) function fn_nominal(font, unicode, glyph) bind(C)
            import :: c_ptr, c_int32_t, c_int
            type(c_ptr), value :: font
            integer(c_int32_t), value :: unicode
            integer(c_int32_t), intent(out) :: glyph
        end function
        integer(c_int32_t) function fn_constant(font, which) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: font
            integer(c_int), value :: which
        end function
        integer(c_int32_t) function fn_glyph_value(font, glyph) bind(C)
            import :: c_ptr, c_int32_t
            type(c_ptr), value :: font
            integer(c_int32_t), value :: glyph
        end function
        integer(c_int) function fn_extended(face, glyph) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: face
            integer(c_int32_t), value :: glyph
        end function
        integer(c_int32_t) function fn_kern(font, glyph, kern, height) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: font
            integer(c_int32_t), value :: glyph, height
            integer(c_int), value :: kern
        end function
        integer(c_int) function fn_variants(font, glyph, dir, start, count, variants) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: font, variants
            integer(c_int32_t), value :: glyph
            integer(c_int), value :: dir, start
            integer(c_int), intent(inout) :: count
        end function
        integer(c_int) function fn_assembly(font, glyph, dir, start, count, parts, italics) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: font, parts
            integer(c_int32_t), value :: glyph
            integer(c_int), value :: dir, start
            integer(c_int), intent(inout) :: count
            integer(c_int32_t), intent(out) :: italics
        end function
        integer(c_int32_t) function fn_overlap(font, dir) bind(C)
            import :: c_ptr, c_int, c_int32_t
            type(c_ptr), value :: font
            integer(c_int), value :: dir
        end function
        type(c_ptr) function fn_buffer() bind(C)
            import :: c_ptr
        end function
        subroutine fn_buffer_do(buffer) bind(C)
            import :: c_ptr
            type(c_ptr), value :: buffer
        end subroutine
        subroutine fn_add(buffer, text, length, offset, count) bind(C)
            import :: c_ptr, c_int32_t, c_int
            type(c_ptr), value :: buffer
            integer(c_int32_t), intent(in) :: text(*)
            integer(c_int), value :: length, offset, count
        end subroutine
        subroutine fn_shape(font, buffer, features, count) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: font, buffer, features
            integer(c_int), value :: count
        end subroutine
        type(c_ptr) function fn_infos(buffer, count) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: buffer
            integer(c_int), intent(out) :: count
        end function
        integer(c_int) function fn_extents(font, glyph, extents) bind(C)
            import :: c_ptr, c_int32_t, c_int, hb_extents_c
            type(c_ptr), value :: font
            integer(c_int32_t), value :: glyph
            type(hb_extents_c), intent(out) :: extents
        end function
    end interface

    interface
        type(c_ptr) function dlopen(name, flags) bind(C)
            import :: c_ptr, c_char, c_int
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int), value :: flags
        end function
        type(c_funptr) function dlsym(handle, name) bind(C)
            import :: c_ptr, c_funptr, c_char
            type(c_ptr), value :: handle
            character(kind=c_char), intent(in) :: name(*)
        end function
    end interface

    procedure(fn_blob), pointer :: hb_blob_create => null()
    procedure(fn_face), pointer :: hb_face_create => null()
    procedure(fn_font), pointer :: hb_font_create => null()
    procedure(fn_nominal), pointer :: hb_font_get_nominal_glyph => null()
    procedure(fn_constant), pointer :: hb_ot_math_get_constant => null()
    procedure(fn_glyph_value), pointer :: hb_ot_math_get_glyph_italics_correction => null()
    procedure(fn_glyph_value), pointer :: hb_ot_math_get_glyph_top_accent_attachment => null()
    procedure(fn_extended), pointer :: hb_ot_math_is_glyph_extended_shape => null()
    procedure(fn_kern), pointer :: hb_ot_math_get_glyph_kerning => null()
    procedure(fn_variants), pointer :: hb_ot_math_get_glyph_variants => null()
    procedure(fn_assembly), pointer :: hb_ot_math_get_glyph_assembly => null()
    procedure(fn_overlap), pointer :: hb_ot_math_get_min_connector_overlap => null()
    procedure(fn_buffer), pointer :: hb_buffer_create => null()
    procedure(fn_buffer_do), pointer :: hb_buffer_guess_segment_properties => null()
    procedure(fn_buffer_do), pointer :: hb_buffer_destroy => null()
    procedure(fn_add), pointer :: hb_buffer_add_codepoints => null()
    procedure(fn_shape), pointer :: hb_shape => null()
    procedure(fn_infos), pointer :: hb_buffer_get_glyph_infos => null()
    procedure(fn_extents), pointer :: hb_font_get_glyph_extents => null()

contains

    logical function harfbuzz_open() result(ok)
        type(c_ptr) :: lib
        lib = dlopen("libharfbuzz.so.0" // c_null_char, 2_c_int)
        if (.not. c_associated(lib)) lib = dlopen("libharfbuzz.0.dylib" // c_null_char, 2_c_int)
        ok = c_associated(lib)
        if (.not. ok) return
        call c_f_procpointer(sym("hb_blob_create"), hb_blob_create)
        call c_f_procpointer(sym("hb_face_create"), hb_face_create)
        call c_f_procpointer(sym("hb_font_create"), hb_font_create)
        call c_f_procpointer(sym("hb_font_get_nominal_glyph"), hb_font_get_nominal_glyph)
        call c_f_procpointer(sym("hb_ot_math_get_constant"), hb_ot_math_get_constant)
        call c_f_procpointer(sym("hb_ot_math_get_glyph_italics_correction"), &
            hb_ot_math_get_glyph_italics_correction)
        call c_f_procpointer(sym("hb_ot_math_get_glyph_top_accent_attachment"), &
            hb_ot_math_get_glyph_top_accent_attachment)
        call c_f_procpointer(sym("hb_ot_math_is_glyph_extended_shape"), &
            hb_ot_math_is_glyph_extended_shape)
        call c_f_procpointer(sym("hb_ot_math_get_glyph_kerning"), hb_ot_math_get_glyph_kerning)
        call c_f_procpointer(sym("hb_ot_math_get_glyph_variants"), hb_ot_math_get_glyph_variants)
        call c_f_procpointer(sym("hb_ot_math_get_glyph_assembly"), hb_ot_math_get_glyph_assembly)
        call c_f_procpointer(sym("hb_ot_math_get_min_connector_overlap"), &
            hb_ot_math_get_min_connector_overlap)
        call c_f_procpointer(sym("hb_buffer_create"), hb_buffer_create)
        call c_f_procpointer(sym("hb_buffer_guess_segment_properties"), &
            hb_buffer_guess_segment_properties)
        call c_f_procpointer(sym("hb_buffer_destroy"), hb_buffer_destroy)
        call c_f_procpointer(sym("hb_buffer_add_codepoints"), hb_buffer_add_codepoints)
        call c_f_procpointer(sym("hb_shape"), hb_shape)
        call c_f_procpointer(sym("hb_buffer_get_glyph_infos"), hb_buffer_get_glyph_infos)
        call c_f_procpointer(sym("hb_font_get_glyph_extents"), hb_font_get_glyph_extents)
    contains
        type(c_funptr) function sym(name)
            character(*), intent(in) :: name
            sym = dlsym(lib, name // c_null_char)
        end function sym
    end function harfbuzz_open

    subroutine hb_load(h, data)
        !! A HarfBuzz font of the bytes, kept here while HarfBuzz reads them.
        type(hb_t), intent(inout), target :: h
        integer(int8), intent(in) :: data(:)
        type(c_ptr) :: blob
        h%data = data
        blob = hb_blob_create(c_loc(h%data), int(size(h%data), c_int), 1_c_int, c_null_ptr, &
            c_null_funptr)
        h%face = hb_face_create(blob, 0_c_int)
        h%font = hb_font_create(h%face)
    end subroutine hb_load

    integer function hb_glyph(h, codepoint) result(g)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: codepoint
        integer(c_int32_t) :: gg
        g = 0
        if (hb_font_get_nominal_glyph(h%font, int(codepoint, c_int32_t), gg) /= 0) g = gg
    end function hb_glyph

    integer function hb_sequence(h, codepoints) result(g)
        !! The one glyph shaping gives for code points, 0 if they stay several.
        type(hb_t), intent(in) :: h
        integer, intent(in) :: codepoints(:)
        type(c_ptr) :: buffer, infos
        integer(c_int) :: n
        integer(c_int32_t), pointer :: info(:)
        buffer = hb_buffer_create()
        n = size(codepoints)
        call hb_buffer_add_codepoints(buffer, int(codepoints, c_int32_t), n, 0_c_int, n)
        call hb_buffer_guess_segment_properties(buffer)
        call hb_shape(h%font, buffer, c_null_ptr, 0_c_int)
        infos = hb_buffer_get_glyph_infos(buffer, n)
        call c_f_pointer(infos, info, [max(1, n)]) ! hb_glyph_info_t begins with the glyph
        g = 0
        if (n == 1) g = info(1)
        call hb_buffer_destroy(buffer)
    end function hb_sequence

    integer function hb_constant(h, which)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: which
        hb_constant = hb_ot_math_get_constant(h%font, int(which, c_int))
    end function hb_constant

    integer function hb_italics(h, g)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        hb_italics = hb_ot_math_get_glyph_italics_correction(h%font, int(g, c_int32_t))
    end function hb_italics

    integer function hb_top_accent(h, g)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        hb_top_accent = hb_ot_math_get_glyph_top_accent_attachment(h%font, int(g, c_int32_t))
    end function hb_top_accent

    logical function hb_extended(h, g)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        hb_extended = hb_ot_math_is_glyph_extended_shape(h%face, int(g, c_int32_t)) /= 0
    end function hb_extended

    integer function hb_kern(h, g, corner, height)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g, corner, height
        hb_kern = hb_ot_math_get_glyph_kerning(h%font, int(g, c_int32_t), int(corner, c_int), &
            int(height, c_int32_t))
    end function hb_kern

    integer function hb_overlap(h, horizontal)
        type(hb_t), intent(in) :: h
        logical, intent(in) :: horizontal
        hb_overlap = hb_ot_math_get_min_connector_overlap(h%font, direction(horizontal))
    end function hb_overlap

    subroutine hb_variants(h, g, horizontal, glyphs, advances)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        logical, intent(in) :: horizontal
        integer, allocatable, intent(out) :: glyphs(:), advances(:)
        type(hb_variant_c), target :: v(64)
        integer(c_int) :: n, total
        n = 64
        total = hb_ot_math_get_glyph_variants(h%font, int(g, c_int32_t), direction(horizontal), &
            0_c_int, n, c_loc(v))
        glyphs = v(1:n)%glyph
        advances = v(1:n)%advance
        if (total > n) glyphs = [glyphs, -1] ! more than the buffer: never equal
    end subroutine hb_variants

    subroutine hb_assembly(h, g, horizontal, parts, italics)
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        logical, intent(in) :: horizontal
        type(hb_part_t), allocatable, intent(out) :: parts(:)
        integer, intent(out) :: italics
        type(hb_part_t), target :: p(32)
        integer(c_int) :: n, total
        integer(c_int32_t) :: it
        n = 32
        total = hb_ot_math_get_glyph_assembly(h%font, int(g, c_int32_t), direction(horizontal), &
            0_c_int, n, c_loc(p), it)
        parts = p(1:n)
        italics = it
    end subroutine hb_assembly

    subroutine hb_extents(h, g, x0, y0, x1, y1)
        !! The ink box, y up, from HarfBuzz's bearing and size.
        type(hb_t), intent(in) :: h
        integer, intent(in) :: g
        integer, intent(out) :: x0, y0, x1, y1
        type(hb_extents_c) :: e
        e = hb_extents_c(0, 0, 0, 0)
        if (hb_font_get_glyph_extents(h%font, int(g, c_int32_t), e) == 0) e = hb_extents_c(0, 0, 0, 0)
        x0 = e%x_bearing
        x1 = e%x_bearing + e%width
        y1 = e%y_bearing
        y0 = e%y_bearing + e%height
    end subroutine hb_extents

    integer(c_int) function direction(horizontal)
        logical, intent(in) :: horizontal
        direction = DIR_TTB
        if (horizontal) direction = DIR_LTR
    end function direction

end module harfbuzz_reference
