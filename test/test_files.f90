program test_files
    !! Fonts of files: opened many times, a large one takes no memory of its own
    !! size, and a file that is replaced gives the new font while the old stays.
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t
    use fortstd_system, only: folder_create_temporary, folder_remove_tree, name_rename, &
        system_page_size
    use fortfont, only: font_t, glyph_t, font_open_file, font_set_hinting, font_glyph
    use font_maker, only: outline_font
    implicit none
    integer, parameter :: MB = 1048576, PADDING = 64 * MB
    type(font_t) :: fonts(4), new
    type(glyph_t) :: before, after
    type(status_t) :: status
    character(len=:), allocatable :: root
    integer(int64) :: used
    integer :: k

    call folder_create_temporary("fortfont-files", root, status)
    if (.not. status%ok()) error stop "no folder for the test"
    call write_file(root // "/font.ttf", [outline_font(1000), spread(0_int8, 1, PADDING)])
    used = resident()
    do k = 1, size(fonts)
        if (.not. font_open_file(fonts(k), root // "/font.ttf", 10 * k)) error stop "the font does not open"
        call font_set_hinting(fonts(k), .true.)
    end do
    if (.not. font_glyph(fonts(4), 65, before)) error stop "no glyph"
    ! One copy would be all of the padding
    if (resident() - used > PADDING / 4) error stop "an open font takes the memory of its file"

    call write_file(root // "/new.ttf", outline_font(2000))
    call name_rename(root // "/new.ttf", root // "/font.ttf", status)
    if (.not. status%ok()) error stop "the file is not replaced"
    if (.not. font_open_file(new, root // "/font.ttf", 40)) error stop "the new font does not open"
    if (new%sfnt%units_per_em /= 2000) error stop "the new file gives the old font"
    if (.not. font_glyph(fonts(4), 65, after)) error stop "the old font has lost its glyph"
    if (any(shape(after%alpha) /= shape(before%alpha))) error stop "the old font has changed"
    if (any(after%alpha /= before%alpha)) error stop "the old font has changed"
    call folder_remove_tree(root, status)

contains

    integer(int64) function resident()
        !! Bytes of this program in main memory, 0 where the system has no such file.
        integer :: u, ios
        integer(int64) :: whole
        resident = 0
        open (newunit=u, file="/proc/self/statm", status="old", action="read", iostat=ios)
        if (ios /= 0) return
        read (u, *) whole, resident
        close (u)
        resident = resident * system_page_size()
    end function resident

    subroutine write_file(path, bytes)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: bytes(:)
        integer :: u
        open (newunit=u, file=path, access="stream", form="unformatted", status="replace")
        write (u) bytes
        close (u)
    end subroutine write_file
end program test_files
