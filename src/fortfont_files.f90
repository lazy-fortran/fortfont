module fortfont_files
    !! Bytes of font files. By fortstd instead of Fortran units, so that fonts
    !! are found wherever fortstd reads files, FortOS included.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_info, file_read_into, file_close, &
        OPEN_READ
    implicit none
    private
    public :: load_bytes, read_bytes

contains

    logical function load_bytes(path, data) result(ok)
        !! All bytes of a file.
        character(*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: data(:)
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status, ignored
        ok = .false.
        call file_open(file, path, OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        ! Tables are found by numbers of four bytes
        if (status%ok() .and. info%size <= huge(1)) then
            allocate (data(info%size))
            ok = read_bytes(file, 1, data)
        end if
        call file_close(file, ignored)
    end function load_bytes

    logical function read_bytes(file, pos, bytes) result(ok)
        !! The bytes from `pos` on, counted from 1. False if the file ends before.
        type(file_t), intent(in) :: file
        integer, intent(in) :: pos
        integer(int8), intent(out), contiguous, target :: bytes(:)
        integer(int64) :: got
        type(status_t) :: status
        bytes = 0
        ok = size(bytes) == 0
        if (ok .or. pos < 1) return
        call file_read_into(file, int(pos - 1, int64), c_loc(bytes), size(bytes, kind=int64), got, status)
        ok = status%ok() .and. got == size(bytes)
    end function read_bytes
end module fortfont_files
