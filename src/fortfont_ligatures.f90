module fortfont_ligatures
    !! The ligatures of a font's GSUB table that every text uses (features
    !! ccmp, rlig and liga): emoji fonts draw flags, skin tones, families and
    !! keycaps with them.
    use iso_fortran_env, only: int8
    use fortfont_tt_binary, only: tt_ushort, tt_ulong, tt_tag_match
    implicit none
    private
    public :: gsub_ligate

    integer, parameter :: LIGATURE = 4, EXTENSION = 7

contains

    subroutine gsub_ligate(data, gsub, glyphs, n)
        !! Replaces the first n glyphs by the ligatures of them, lookup by lookup.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: gsub ! offset of the table, 0 without
        integer, intent(inout) :: glyphs(:), n
        integer :: features, lookups, feature, k, j, at
        logical, allocatable :: wanted(:)
        if (gsub == 0) return
        features = gsub + tt_ushort(data, gsub + 6)
        lookups = gsub + tt_ushort(data, gsub + 8)
        allocate (wanted(0:tt_ushort(data, lookups)), source=.false.)
        do k = 0, tt_ushort(data, features) - 1
            at = features + 2 + 6 * k
            if (.not. (tt_tag_match(data, at, "ccmp") .or. tt_tag_match(data, at, "rlig") .or. &
                tt_tag_match(data, at, "liga"))) cycle
            feature = features + tt_ushort(data, at + 4)
            do j = 0, tt_ushort(data, feature + 2) - 1
                at = tt_ushort(data, feature + 4 + 2 * j)
                if (at < ubound(wanted, 1)) wanted(at) = .true.
            end do
        end do
        do k = 0, ubound(wanted, 1) - 1
            if (wanted(k)) call apply(data, lookups + tt_ushort(data, lookups + 2 + 2 * k), glyphs, n)
        end do
    end subroutine gsub_ligate

    subroutine apply(data, lookup, glyphs, n)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: lookup
        integer, intent(inout) :: glyphs(:), n
        integer :: at, k, sub, kind, set, length, joined
        at = 1
        do while (at <= n)
            do k = 0, tt_ushort(data, lookup + 4) - 1
                kind = tt_ushort(data, lookup)
                sub = lookup + tt_ushort(data, lookup + 6 + 2 * k)
                if (kind == EXTENSION) then
                    kind = tt_ushort(data, sub + 2)
                    sub = sub + tt_ulong(data, sub + 4)
                end if
                if (kind /= LIGATURE) return
                set = covered(data, sub + tt_ushort(data, sub + 2), glyphs(at))
                if (set < 0 .or. set >= tt_ushort(data, sub + 4)) cycle
                call ligature_of(data, sub + tt_ushort(data, sub + 6 + 2 * set), glyphs(at:n), &
                    joined, length)
                if (length == 0) cycle
                glyphs(at) = joined
                glyphs(at + 1:n - length + 1) = glyphs(at + length:n)
                n = n - length + 1
                exit
            end do
            at = at + 1
        end do
    end subroutine apply

    pure subroutine ligature_of(data, set, glyphs, joined, length)
        !! The first ligature of a set whose components are the next glyphs.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: set, glyphs(:)
        integer, intent(out) :: joined, length ! 0 if there is none
        integer :: k, j, at, parts
        joined = 0
        length = 0
        do k = 0, tt_ushort(data, set) - 1
            at = set + tt_ushort(data, set + 2 + 2 * k)
            parts = tt_ushort(data, at + 2)
            if (parts > size(glyphs)) cycle
            do j = 2, parts
                if (tt_ushort(data, at + 2 * j) /= glyphs(j)) exit
            end do
            if (j <= parts) cycle
            joined = tt_ushort(data, at)
            length = parts
            return
        end do
    end subroutine ligature_of

    pure integer function covered(data, table, glyph) result(index)
        !! The glyph's index in a coverage table, -1 without.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table, glyph
        integer :: low, high, middle, at
        index = -1
        low = 0
        high = tt_ushort(data, table + 2) - 1
        do while (low <= high)
            middle = (low + high) / 2
            if (tt_ushort(data, table) == 1) then
                at = table + 4 + 2 * middle
                if (tt_ushort(data, at) == glyph) index = middle
                if (index >= 0) return
            else
                at = table + 4 + 6 * middle
                if (tt_ushort(data, at) <= glyph .and. glyph <= tt_ushort(data, at + 2)) then
                    index = tt_ushort(data, at + 4) + glyph - tt_ushort(data, at)
                    return
                end if
            end if
            if (tt_ushort(data, at) < glyph) then
                low = middle + 1
            else
                high = middle - 1
            end if
        end do
    end function covered

end module fortfont_ligatures
