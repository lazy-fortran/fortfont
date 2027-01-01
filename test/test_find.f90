program test_find
    !! Font discovery over a font folder written here: families case-insensitively,
    !! bitmap strikes of the asked size before the nearest, unknown families empty,
    !! office families by their metric-compatible substitutes, the cache reused
    !! and refreshed when a file appears.
    use iso_c_binding, only: c_int, c_char, c_null_char
    use iso_fortran_env, only: int8
    use fortstd_status, only: status_t
    use fortstd_system, only: folder_create, folder_remove_tree
    use fortfont_find, only: font_find, font_index_rebuild, font_index_refresh, font_substitutes, font_find_office
    use font_maker, only: outline_font, bitmap_font, colour_font
    implicit none
    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name="setenv")
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function
    end interface
    character(len=:), allocatable :: root, path, matched
    character, parameter :: tab = achar(9)
    integer :: failures, checked, face, k, u
    type(status_t) :: status
    character(len=256) :: tmp
    character(len=:), allocatable :: dirs(:)

    failures = 0
    checked = 0
    call get_environment_variable("TMPDIR", tmp)
    if (len_trim(tmp) == 0) tmp = "/tmp"
    root = trim(tmp) // "/fortfont-test-find"
    dirs = [character(len=len(root) + 16) :: root, root // "/data", root // "/data/fonts", &
        root // "/data/fonts/sub", root // "/cache"]
    call folder_remove_tree(root, status)
    do k = 1, size(dirs)
        call folder_create(trim(dirs(k)), status)
        call check(status%ok(), "folder for the test made")
    end do
    if (setenv("FORTFONT_PATH" // c_null_char, root // "/data/fonts" // c_null_char, 1) /= 0 .or. &
        setenv("XDG_CACHE_HOME" // c_null_char, root // "/cache" // c_null_char, 1) /= 0) &
        error stop "setenv failed"
    call write_file(root // "/data/fonts/outline.ttf", outline_font(1000))
    call write_file(root // "/data/fonts/sub/bitmap11.otb", bitmap_font(11))
    call write_file(root // "/data/fonts/sub/bitmap16.otb", bitmap_font(16))
    ! as chicago95's .otb: an empty glyf table beside the bitmap strike
    call write_file(root // "/data/fonts/sub/bitmap20.otb", bitmap_font(20, empty_glyf=.true.))
    ! As Aptos Display: typographic family Maker Outline, style Display.
    call write_file(root // "/data/fonts/display.ttf", outline_font(1000, "Maker Display", &
        [character(16) :: "Maker Outline", "Display"]))
    call write_file(root // "/data/fonts/carlito.ttf", outline_font(1000, "Carlito"))
    ! Cambria installed without its italic, Caladea with it
    call write_file(root // "/data/fonts/cambria.ttf", outline_font(1000, "Cambria"))
    call write_file(root // "/data/fonts/caladea-italic.ttf", outline_font(1000, "Caladea Italic", &
        [character(16) :: "Caladea", "Italic"], italic=.true.))
    ! A cache with a whole line and one that was cut off.
    open (newunit=u, file=root // "/cache/fortfont-index.txt", status="replace")
    write (u, '(a)') "fortfont-index 5"
    write (u, '(a)') "key of other folders"
    call note(root // "/data/fonts/carlito.ttf", "Noted" // tab // "Regular" // tab // "Noted" // tab)
    call note(root // "/data/fonts/outline.ttf", "Mak")
    close (u)
    call font_find("Noted", "", 0, path, face)
    call check(ends_with(path, "/carlito.ttf"), "the cache is used")
    call font_find("Maker Outline", "", 0, path, face)
    call check(ends_with(path, "/outline.ttf"), "a line that was cut off is not")
    call font_index_rebuild()

    call font_find("maker OUTLINE", "Regular", 0, path, face, matched)
    call check(ends_with(path, "/outline.ttf") .and. matched == "Maker Outline", &
        "family found case-insensitively")
    call font_find("Maker Bitmap", "Regular", 16, path, face)
    call check(ends_with(path, "/bitmap16.otb"), "strike of the asked size")
    call font_find("Maker Bitmap", "Regular", 11, path, face)
    call check(ends_with(path, "/bitmap11.otb"), "other strike of the asked size")
    call font_find("Maker Bitmap", "Regular", 13, path, face)
    call check(ends_with(path, "/bitmap11.otb"), "nearest strike otherwise")
    call font_find("Maker Display", "Regular", 0, path, face)
    call check(ends_with(path, "/display.ttf"), "family found by its legacy name")
    call font_find("Maker Outline", "", 0, path, face)
    call check(ends_with(path, "/outline.ttf"), "own family before a typographic family")
    call font_find("* outline", "", 0, path, face, matched)
    call check(matched == "Maker Outline", "family found by the end of its name")
    call font_find("Maker Bitmap", "Regular", 20, path, face)
    call check(ends_with(path, "/bitmap20.otb"), "bitmap font with an empty glyf table at its size")
    call font_find("Maker Bitmap", "Regular", 0, path, face)
    call check(len(path) == 0, "no bitmap-only font for a request of any size")
    call font_find("No Such Family", "Regular", 0, path, face)
    call check(len(path) == 0, "unknown family gives no path")

    ! Office families: their own font, else a metric-compatible one, else none here
    call check(all(font_substitutes("Segoe UI") == [character(24) :: "Selawik", "Liberation Sans"]) .and. &
        size(font_substitutes("Maker Outline")) == 0, "office substitutes in order")
    call check(all(font_substitutes("SimSun") == [character(24) :: "Noto Serif CJK SC", "Noto Sans CJK SC"]) &
        .and. all(font_substitutes("宋体") == font_substitutes("SimSun")) .and. &
        all(font_substitutes("MS Gothic") == [character(24) :: "Noto Sans CJK JP", "Noto Serif CJK JP"]), &
        "Chinese and Japanese fonts by Noto CJK")
    call check(all(font_substitutes("Book Antiqua") == [character(24) :: "P052", "TeX Gyre Pagella"]), &
        "Book Antiqua by the Palatino clones")
    call check(all(font_substitutes("HelveticaNeueLT Std Lt") == font_substitutes("Helvetica")) .and. &
        any(font_substitutes("Helvetica Neue Condensed") == "Arial Narrow") .and. size(font_substitutes("Helv")) == 0, &
        "the cuts of Helvetica as Arial")
    call check(all(font_substitutes("Helvetica") == [character(24) :: "Arial", "Liberation Sans", &
        "Nimbus Sans"]) .and. all(font_substitutes("Carlito") == [character(24) :: "Calibri"]), &
        "Helvetica by Arial as on Windows, Carlito by Calibri")
    call font_find_office("Calibri", "Regular", path, face, matched)
    call check(ends_with(path, "/carlito.ttf") .and. matched == "Carlito", "Carlito for Calibri")
    call font_find_office("Cambria", "Italic", path, face, matched)
    call check(ends_with(path, "/caladea-italic.ttf") .and. matched == "Caladea", &
        "a substitute's italic for a family installed without one")
    call font_find_office("Cambria", "Regular", path, face, matched)
    call check(ends_with(path, "/cambria.ttf") .and. matched == "Cambria", "the family itself where it has the cut")
    call check(any(font_substitutes("Tw Cen MT Condensed") == "Arial Narrow") .and. &
        any(font_substitutes("Tw Cen MT") == "Liberation Sans Narrow"), "narrow cuts by a narrow sans")
    call font_find_office("Maker Outline", "Regular", path, face, matched)
    call check(ends_with(path, "/outline.ttf") .and. matched == "Maker Outline", "an installed family itself")
    call font_find_office("No Such Office Font", "Regular", path, face, matched)
    call check(len(path) == 0 .and. matched == "", "no font where the fallback is missing too")

    ! A new file appears: the cache is refreshed for it, the rest reused.
    call write_file(root // "/data/fonts/colour.ttf", colour_font(20))
    call font_index_rebuild()
    call font_find("Maker Colour", "", 0, path, face)
    call check(ends_with(path, "/colour.ttf"), "new font found")
    call font_find("Maker Outline", "", 0, path, face)
    call check(ends_with(path, "/outline.ttf"), "old fonts still found")

    ! Without a change only the folders are looked at: what stands in a file
    ! that was overwritten in its place is not noticed, a new file is.
    call overwrite(root // "/data/fonts/colour.ttf")
    call font_index_refresh()
    call font_find("Maker Colour", "", 0, path, face)
    call check(ends_with(path, "/colour.ttf"), "no file is read while the folders are as before")
    call write_file(root // "/data/fonts/sub/later.ttf", outline_font(1000, "Maker Later"))
    call font_index_refresh()
    call font_find("Maker Later", "", 0, path, face)
    call check(ends_with(path, "/later.ttf"), "a font that appears in a folder below is found")
    call font_find("Maker Colour", "", 0, path, face)
    call check(len(path) == 0, "then the overwritten one is read as well")

    call folder_remove_tree(root, status)
    write (*, '(a, i0, a, i0, a)') "find: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine overwrite(name)
        character(*), intent(in) :: name
        integer :: u
        open (newunit=u, file=name, status="old", access="stream", form="unformatted", action="readwrite")
        write (u, pos=1) "no font"
        close (u, status="keep")
        open (newunit=u, file=name, status="old", access="stream", form="unformatted", position="append")
        write (u) "longer than before"
        close (u)
    end subroutine overwrite

    subroutine note(font, names)
        character(*), intent(in) :: font, names
        integer :: bytes
        inquire (file=font, size=bytes)
        write (u, '(2a, i0, 2a)') font, tab // "0" // tab, bytes, &
            tab // "400" // tab // "0" // tab // "1" // tab, names
    end subroutine note

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    logical function ends_with(s, tail)
        character(*), intent(in) :: s, tail
        ends_with = .false.
        if (len(s) < len(tail)) return
        ends_with = s(len(s) - len(tail) + 1:) == tail
    end function ends_with

    subroutine write_file(path, bytes)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: bytes(:)
        integer :: u
        open (newunit=u, file=path, access="stream", form="unformatted", status="replace")
        write (u) bytes
        close (u)
    end subroutine write_file

end program test_find
