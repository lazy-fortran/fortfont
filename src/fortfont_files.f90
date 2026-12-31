module fortfont_files
    !! Bytes of font files. By fortstd instead of Fortran units, so that fonts
    !! are found wherever fortstd reads files, FortOS included.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_map_t, file_open, file_info, file_map, &
        file_read_into, file_close, OPEN_READ
    use fortstd_parallel, only: lock_t, lock_take, lock_give
    implicit none
    private
    public :: file_bytes, memory_bytes, read_bytes

    type :: kept_t
        integer(int8), pointer, contiguous :: bytes(:) => null()
        integer(int64) :: device = 0, id = 0, modified = 0 ! of the file, 0 for bytes from memory
    end type kept_t
    type(kept_t), allocatable, save :: kept(:)
    integer, save :: nkept = 0
    type(lock_t), save :: lock ! of both

contains

    logical function file_bytes(path, bytes) result(ok)
        !! All bytes of a file, the same memory for all who ask, until the
        !! program ends: fonts are copied freely and do not count their users.
        !! Mapped, so that only the parts in use take memory, and programs share
        !! them.
        character(*), intent(in) :: path
        integer(int8), pointer, contiguous, intent(out) :: bytes(:)
        type(file_t) :: file
        type(file_info_t) :: info
        type(file_map_t) :: map
        type(status_t) :: status, ignored
        integer :: k
        ok = .false.
        nullify (bytes)
        call file_open(file, path, OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        ! Tables are found by numbers of four bytes
        if (status%ok() .and. info%size <= huge(1)) then
            call lock_take(lock)
            do k = 1, nkept
                ! Without a number the file cannot be told from others
                if (info%id == 0 .or. kept(k)%id /= info%id .or. kept(k)%device /= info%device .or. &
                    kept(k)%modified /= info%modified .or. size(kept(k)%bytes) /= info%size) cycle
                bytes => kept(k)%bytes
                ok = .true.
                exit
            end do
            if (.not. ok) then
                call file_map(file, map, status)
                ok = status%ok()
                if (ok) then
                    bytes => map%bytes
                else ! a system without mapping
                    allocate (bytes(info%size))
                    ok = read_bytes(file, 1, bytes)
                    if (.not. ok) deallocate (bytes)
                end if
                if (ok) call keep(kept_t(bytes, info%device, info%id, info%modified))
            end if
            call lock_give(lock)
        end if
        call file_close(file, ignored)
    end function file_bytes

    subroutine memory_bytes(data, bytes)
        !! A copy of `data` that stays until the program ends, one for all who
        !! ask with the same bytes.
        integer(int8), intent(in) :: data(:)
        integer(int8), pointer, contiguous, intent(out) :: bytes(:)
        integer :: k
        call lock_take(lock)
        nullify (bytes)
        do k = 1, nkept
            if (kept(k)%id /= 0 .or. size(kept(k)%bytes) /= size(data)) cycle
            if (any(kept(k)%bytes /= data)) cycle
            bytes => kept(k)%bytes
            exit
        end do
        if (.not. associated(bytes)) then
            allocate (bytes(size(data)), source=data)
            call keep(kept_t(bytes))
        end if
        call lock_give(lock)
    end subroutine memory_bytes

    subroutine keep(new)
        type(kept_t), intent(in) :: new
        type(kept_t), allocatable :: more(:)
        if (.not. allocated(kept)) allocate (kept(16))
        if (nkept == size(kept)) then
            allocate (more(2 * nkept))
            more(:nkept) = kept
            call move_alloc(more, kept)
        end if
        nkept = nkept + 1
        kept(nkept) = new
    end subroutine keep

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
