module fortfont_cff_hint
    !! The vertical hinting of CFF outlines as FreeType's CFF engine (by Adobe)
    !! does it: the horizontal stems a charstring declares move to whole pixels,
    !! those in an alignment zone to the zone's edge, and the coordinates between
    !! them are interpolated. Horizontal positions stay. Numbers are 16.16.
    use iso_fortran_env, only: int64
    implicit none
    private
    public :: map_t, cff_zones_t, cff_hints_t, hints_start, hints_stem, hints_map_for, hints_use, hints_y

    integer, parameter :: ik = int64
    integer(ik), parameter :: ONE = 65536, HALF = 32768
    integer, parameter :: MAX_STEMS = 192

    type :: cff_zones_t
        !! What a private dict says about alignment zones, in font units.
        integer :: blue(14) = 0, other(10) = 0, family(14) = 0, family_other(10) = 0
        integer :: n_blue = 0, n_other = 0, n_family = 0, n_family_other = 0
        integer :: shift = 7, fuzz = 1, language_group = 0
        integer(ik) :: scale = 2597 ! 0.039625
    end type cff_zones_t

    type :: zone_t
        logical :: bottom = .false.
        integer(ik) :: low = 0, high = 0, flat = 0, target = 0
    end type zone_t

    ! Flags of an edge.
    integer, parameter :: GHOST_BOTTOM = 1, GHOST_TOP = 2, PAIR_BOTTOM = 4, PAIR_TOP = 8, &
        LOCKED = 16, SYNTHETIC = 32

    type :: edge_t
        integer :: flags = 0, stem = 0
        integer(ik) :: at = 0      ! in the charstring, font units
        integer(ik) :: to = 0      ! in the picture, pixels
        integer(ik) :: scale = 0   ! from here to the next edge
    end type edge_t

    type :: map_t
        logical :: valid = .false.
        integer :: n = 0
        type(edge_t) :: edges(MAX_STEMS + 4)
    end type map_t

    type :: cff_hints_t
        !! The hints of one glyph while its charstring runs.
        integer(ik) :: scale = 0 ! pixels per font unit
        type(zone_t) :: zones(12)
        integer :: n_zones = 0
        logical :: flat_overshoot = .false., em_box = .false.
        type(edge_t) :: em_bottom, em_top
        integer(ik) :: shift = 0, fuzz = 0
        integer :: n_stems = 0
        integer(ik) :: low(MAX_STEMS) = 0, high(MAX_STEMS) = 0
        integer(ik) :: low_to(MAX_STEMS) = 0, high_to(MAX_STEMS) = 0
        logical :: used(MAX_STEMS) = .false.
        type(map_t) :: first, now
    end type cff_hints_t

contains

    subroutine hints_start(h, dict, scale)
        !! The zones of a private dict at `scale` pixels per font unit.
        type(cff_hints_t), intent(out) :: h
        type(cff_zones_t), intent(in) :: dict
        integer(ik), intent(in) :: scale
        integer(ik), parameter :: EM_LOW = -120 * ONE, EM_HIGH = 880 * ONE
        integer(ik) :: highest, limit, boost, best, unit, diff
        integer :: k, j
        h%scale = scale
        h%shift = dict%shift * ONE
        h%fuzz = dict%fuzz * ONE
        if (dict%language_group == 1) then
            h%em_box = dict%n_blue == 0
            if (dict%n_blue == 4) h%em_box = all(dict%blue(1:2) * ONE < EM_LOW) .and. &
                all(dict%blue(3:4) * ONE > EM_HIGH)
        end if
        if (h%em_box) then ! ideographs without zones: the box they fill
            h%em_bottom = edge_t(flags=ior(GHOST_BOTTOM, LOCKED + SYNTHETIC), at=EM_LOW - 1, &
                scale=scale, to=whole(mul(EM_LOW - 1, scale)) - HALF)
            h%em_top = edge_t(flags=ior(GHOST_TOP, LOCKED + SYNTHETIC), at=EM_HIGH + 1, &
                scale=scale, to=whole(mul(EM_HIGH + 1, scale)) + HALF)
            return
        end if
        highest = 0
        do k = 1, dict%n_blue - 1, 2
            call add_zone(dict%blue(k), dict%blue(k + 1), k == 1)
        end do
        do k = 1, dict%n_other - 1, 2
            call add_zone(dict%other(k), dict%other(k + 1), .true.)
        end do
        ! A zone less than a pixel from the family's takes its place.
        unit = div(ONE, scale)
        do k = 1, h%n_zones
            associate (z => h%zones(k))
                best = huge(best)
                limit = z%flat
                if (z%bottom) then
                    do j = 2, dict%n_family_other, 2
                        call nearer(dict%family_other(j) * ONE)
                    end do
                    if (dict%n_family >= 2) call nearer(dict%family(2) * ONE)
                else
                    do j = 3, dict%n_family, 2
                        call nearer(dict%family(j) * ONE)
                    end do
                end if
            end associate
        end do
        limit = dict%scale
        if (highest > 0) limit = min(limit, div(ONE, highest))
        boost = 0
        if (scale < limit) then ! small text: no overshoot, and zones round outwards
            h%flat_overshoot = .true.
            boost = min(39322 - mul_div(39322_ik, scale, limit), HALF - 1)
        end if
        do k = 1, h%n_zones
            associate (z => h%zones(k))
                z%target = whole(mul(z%flat, scale) + merge(-boost, boost, z%bottom))
            end associate
        end do
    contains
        subroutine add_zone(low, high, bottom)
            integer, intent(in) :: low, high
            logical, intent(in) :: bottom
            if (high < low) return
            highest = max(highest, (high - low) * ONE)
            h%n_zones = h%n_zones + 1
            h%zones(h%n_zones) = zone_t(bottom=bottom, low=low * ONE, high=high * ONE, &
                flat=merge(high, low, bottom) * ONE)
        end subroutine add_zone

        subroutine nearer(edge)
            integer(ik), intent(in) :: edge
            diff = abs(limit - edge)
            if (diff >= best .or. diff >= unit) return
            best = diff
            h%zones(k)%flat = edge
        end subroutine nearer
    end subroutine hints_start

    subroutine hints_stem(h, low, high)
        !! A horizontal stem of the charstring.
        type(cff_hints_t), intent(inout) :: h
        integer(ik), intent(in) :: low, high
        if (h%n_stems == MAX_STEMS) return
        h%n_stems = h%n_stems + 1
        h%low(h%n_stems) = low
        h%high(h%n_stems) = high
    end subroutine hints_stem

    subroutine hints_use(h, active)
        !! The coordinates that follow are placed by these stems.
        type(cff_hints_t), intent(inout) :: h
        logical, intent(in) :: active(:)
        call hints_map_for(h, active, h%now)
    end subroutine hints_use

    subroutine hints_map_for(h, active, map)
        !! The map of the active stems. Its stems keep their places in every
        !! later map of the glyph.
        type(cff_hints_t), intent(inout) :: h
        logical, intent(in) :: active(:)
        type(map_t), intent(out) :: map
        integer :: k
        if (.not. h%first%valid) call build(h, spread(.true., 1, h%n_stems), .true., h%first)
        call build(h, active, .false., map)
        do k = 1, map%n
            associate (e => map%edges(k))
                if (iand(e%flags, SYNTHETIC) /= 0) cycle
                if (is_top(e)) then
                    h%high_to(e%stem) = e%to
                else
                    h%low_to(e%stem) = e%to
                end if
                h%used(e%stem) = .true.
            end associate
        end do
    end subroutine hints_map_for

    integer(ik) function hints_y(h, y) result(to)
        !! Where height y (font units) goes, in pixels.
        type(cff_hints_t), intent(in) :: h
        integer(ik), intent(in) :: y
        to = mapped(h%now, y, h%scale)
    end function hints_y

    subroutine build(h, active, is_first, map)
        type(cff_hints_t), intent(in) :: h
        logical, intent(in) :: active(:), is_first
        type(map_t), intent(out) :: map
        type(edge_t) :: bottom, top
        logical :: rest(h%n_stems), captured
        integer :: k
        rest = .false.
        k = min(size(active), h%n_stems)
        rest(:k) = active(:k)
        if (h%em_box) then
            call insert(h, map, h%em_bottom, edge_t(), is_first)
            call insert(h, map, edge_t(), h%em_top, is_first)
        end if
        do k = 1, h%n_stems
            if (.not. rest(k)) cycle
            call stem_edges(h, k, bottom, top)
            captured = iand(ior(bottom%flags, top%flags), LOCKED) /= 0
            if (.not. captured) call capture(h, bottom, top, captured)
            if (.not. captured) cycle
            call insert(h, map, bottom, top, is_first)
            rest(k) = .false.
        end do
        if (is_first) then
            captured = map%n == 0
            if (.not. captured) captured = map%edges(1)%at > 0 .or. map%edges(map%n)%at < 0
            if (captured) call insert(h, map, edge_t(flags=ior(GHOST_BOTTOM, LOCKED + SYNTHETIC), &
                scale=h%scale), edge_t(), is_first)
        else
            do k = 1, h%n_stems
                if (.not. rest(k)) cycle
                call stem_edges(h, k, bottom, top)
                call insert(h, map, bottom, top, is_first)
            end do
        end if
        call adjust(map)
        map%valid = .true.
    end subroutine build

    subroutine stem_edges(h, k, bottom, top)
        !! The two edges of stem k, or the one of a ghost stem (width -20, -21).
        type(cff_hints_t), intent(in) :: h
        integer, intent(in) :: k
        type(edge_t), intent(out) :: bottom, top
        integer(ik) :: width
        width = h%high(k) - h%low(k)
        if (width == -21 * ONE) then
            bottom = edge_t(flags=GHOST_BOTTOM, at=h%high(k))
        else if (width == -20 * ONE) then
            top = edge_t(flags=GHOST_TOP, at=h%low(k))
        else
            bottom = edge_t(flags=PAIR_BOTTOM, at=min(h%low(k), h%high(k)))
            top = edge_t(flags=PAIR_TOP, at=max(h%low(k), h%high(k)))
        end if
        bottom%stem = k
        top%stem = k
        bottom%scale = h%scale
        top%scale = h%scale
        bottom%to = mul(bottom%at, h%scale)
        top%to = mul(top%at, h%scale)
        if (.not. h%used(k)) return
        if (bottom%flags /= 0) then
            bottom%to = h%low_to(k)
            bottom%flags = ior(bottom%flags, LOCKED)
        end if
        if (top%flags /= 0) then
            top%to = h%high_to(k)
            top%flags = ior(top%flags, LOCKED)
        end if
    end subroutine stem_edges

    subroutine capture(h, bottom, top, captured)
        !! Moves a stem with an edge in an alignment zone there.
        type(cff_hints_t), intent(in) :: h
        type(edge_t), intent(inout) :: bottom, top
        logical, intent(out) :: captured
        integer(ik) :: to, move
        integer :: k
        captured = .false.
        move = 0
        do k = 1, h%n_zones
            associate (z => h%zones(k))
                if (z%bottom .and. bottom%flags /= 0) then
                    if (z%low - h%fuzz <= bottom%at .and. bottom%at <= z%high + h%fuzz) then
                        to = whole(bottom%to)
                        if (h%flat_overshoot) then
                            to = z%target
                        else if (z%high - bottom%at >= h%shift) then
                            to = min(to, z%target - HALF)
                        end if
                        move = to - bottom%to
                        captured = .true.
                        exit
                    end if
                end if
                if (.not. z%bottom .and. top%flags /= 0) then
                    if (z%low - h%fuzz <= top%at .and. top%at <= z%high + h%fuzz) then
                        to = whole(top%to)
                        if (h%flat_overshoot) then
                            to = z%target
                        else if (top%at - z%low >= h%shift) then
                            to = max(to, z%target + HALF)
                        end if
                        move = to - top%to
                        captured = .true.
                        exit
                    end if
                end if
            end associate
        end do
        if (.not. captured) return
        if (bottom%flags /= 0) then
            bottom%to = bottom%to + move
            bottom%flags = ior(bottom%flags, LOCKED)
        end if
        if (top%flags /= 0) then
            top%to = top%to + move
            top%flags = ior(top%flags, LOCKED)
        end if
    end subroutine capture

    subroutine insert(h, map, bottom, top, is_first)
        !! Adds a stem's edges in order; one that overlaps those there is dropped.
        type(cff_hints_t), intent(in) :: h
        type(map_t), intent(inout) :: map
        type(edge_t), intent(in) :: bottom, top
        logical, intent(in) :: is_first
        type(edge_t) :: a, b
        logical :: pair
        integer :: k, n
        integer(ik) :: middle, half_width
        pair = bottom%flags /= 0 .and. top%flags /= 0
        a = bottom
        if (bottom%flags == 0) a = top
        b = top
        if (pair .and. b%at < a%at) return
        do k = 1, map%n
            if (map%edges(k)%at >= a%at) exit
        end do
        if (k <= map%n) then
            if (map%edges(k)%at == a%at) return
            if (pair .and. map%edges(k)%at <= b%at) return
            if (iand(map%edges(k)%flags, PAIR_TOP) /= 0) return
        end if
        if (.not. is_first .and. iand(a%flags, LOCKED) == 0) then
            if (pair) then ! the middle follows the zones, the width stays
                middle = mapped(h%first, (a%at + b%at) / 2, h%scale)
                half_width = mul((b%at - a%at) / 2, h%scale)
                a%to = middle - half_width
                b%to = middle + half_width
            else
                a%to = mapped(h%first, a%at, h%scale)
            end if
        end if
        if (k > 1) then
            if (a%to < map%edges(k - 1)%to) return
        end if
        if (k <= map%n) then
            if (merge(b%to, a%to, pair) > map%edges(k)%to) return
        end if
        n = merge(2, 1, pair)
        if (map%n + n > size(map%edges)) return
        map%edges(k + n:map%n + n) = map%edges(k:map%n)
        map%edges(k) = a
        if (pair) map%edges(k + 1) = b
        map%n = map%n + n
    end subroutine insert

    subroutine adjust(map)
        !! Moves every stem not locked by the least that puts one of its edges
        !! on a pixel boundary and keeps half a pixel to its neighbours.
        type(map_t), intent(inout) :: map
        integer :: i, j, k, n_late, late(MAX_STEMS)
        integer(ik) :: up, down, move, late_up(MAX_STEMS)
        logical :: room_up, room_down, wanted
        n_late = 0
        i = 1
        do while (i <= map%n)
            associate (e => map%edges)
                j = merge(i + 1, i, iand(e(i)%flags, PAIR_BOTTOM) /= 0)
                if (iand(e(i)%flags, LOCKED) == 0) then
                    down = max(-modulo(e(i)%to, ONE), -modulo(e(j)%to, ONE))
                    up = min(modulo(-e(i)%to, ONE), modulo(-e(j)%to, ONE))
                    room_up = j >= map%n
                    if (.not. room_up) room_up = e(j + 1)%to >= e(j)%to + up + HALF
                    room_down = i == 1
                    if (.not. room_down) room_down = e(i - 1)%to <= e(i)%to + down - HALF
                    wanted = .false. ! a later chance to move up
                    if (room_up .and. room_down) then
                        move = merge(down, up, -down < up)
                    else if (room_up) then
                        move = up
                    else if (room_down) then
                        move = down
                        wanted = up < -down
                    else
                        move = 0
                        wanted = .true.
                    end if
                    if (wanted .and. j < map%n) then
                        if (iand(e(j + 1)%flags, LOCKED) == 0) then
                            n_late = n_late + 1
                            late(n_late) = j
                            late_up(n_late) = up - move
                        end if
                    end if
                    e(i)%to = e(i)%to + move
                    if (j > i) e(j)%to = e(j)%to + move
                end if
                ! As in FreeType, the slopes do not follow the late moves below.
                do k = max(i, 2), j
                    if (e(k)%at /= e(k - 1)%at) &
                        e(k - 1)%scale = div(e(k)%to - e(k - 1)%to, e(k)%at - e(k - 1)%at)
                end do
                i = j + 1
            end associate
        end do
        do k = n_late, 1, -1
            j = late(k)
            associate (e => map%edges)
                if (e(j + 1)%to < e(j)%to + late_up(k) + HALF) cycle
                e(j)%to = e(j)%to + late_up(k)
                if (iand(e(j)%flags, PAIR_TOP) /= 0) e(j - 1)%to = e(j - 1)%to + late_up(k)
            end associate
        end do
    end subroutine adjust

    integer(ik) function mapped(map, y, scale) result(to)
        type(map_t), intent(in) :: map
        integer(ik), intent(in) :: y, scale
        integer :: k
        if (map%n == 0) then
            to = mul(y, scale)
            return
        end if
        do k = map%n, 1, -1
            if (y >= map%edges(k)%at) exit
        end do
        if (k == 0) then
            to = map%edges(1)%to + mul(y - map%edges(1)%at, scale)
        else
            to = map%edges(k)%to + mul(y - map%edges(k)%at, map%edges(k)%scale)
        end if
    end function mapped

    pure logical function is_top(e)
        type(edge_t), intent(in) :: e
        is_top = iand(e%flags, GHOST_TOP + PAIR_TOP) /= 0
    end function is_top

    elemental integer(ik) function whole(v)
        integer(ik), intent(in) :: v
        whole = v + HALF - modulo(v + HALF, ONE)
    end function whole

    elemental integer(ik) function mul(a, b)
        integer(ik), intent(in) :: a, b
        mul = sign((abs(a * b) + HALF) / ONE, a * b)
    end function mul

    elemental integer(ik) function div(a, b)
        integer(ik), intent(in) :: a, b
        div = mul_div(a, ONE, b)
    end function div

    elemental integer(ik) function mul_div(a, b, c)
        integer(ik), intent(in) :: a, b, c
        mul_div = sign((abs(a * b) + abs(c) / 2) / abs(c), a * b)
        if (c < 0) mul_div = -mul_div
    end function mul_div

end module fortfont_cff_hint
