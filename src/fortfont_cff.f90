module fortfont_cff
    !! Outlines of OpenType fonts with CFF data (.otf, the Noto CJK
    !! collections): the Type 2 charstrings of the CFF table run into moves,
    !! lines and cubic curves in font units. CID-keyed fonts take their local subroutines
    !! from the font dict FDSelect assigns to the glyph.
    use iso_fortran_env, only: int8, int64, dp => real64
    use fortfont_cff_hint, only: cff_zones_t, cff_hints_t, hints_start, hints_stem, hints_use, &
        hints_map_for, hints_y, map_t
    use fortfont_tt_binary, only: tt_byte, tt_ushort, tt_ulong
    use fortfont_tt_outlines, only: tt_vertex_t, TT_VMOVE, TT_VLINE, TT_VCUBIC
    implicit none
    private
    public :: cff_t, cff_open, cff_glyph_shape

    type :: cff_t
        !! Offsets (0-based, into the font file) of the CFF table's parts.
        integer :: base = 0, charstrings = 0, gsubrs = 0
        integer :: private_off = 0, private_size = 0
        integer :: fdarray = 0, fdselect = 0
        logical :: ok = .false.
    end type cff_t

    integer, parameter :: MAX_STACK = 48, MAX_DEPTH = 10

contains

    subroutine cff_open(data, table, cff)
        !! The CFF table at offset `table`.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table
        type(cff_t), intent(out) :: cff
        integer :: p, top, top_end, priv_size, priv_off, cstype
        real(dp) :: ops(MAX_STACK)
        integer :: nops, op
        cff%base = table
        p = table + tt_byte(data, table + 2)          ! header size
        p = index_end(data, p)                       ! names
        call index_item(data, p, 0, top, top_end)    ! the first top dict
        p = index_end(data, p)                       ! top dicts
        p = index_end(data, p)                       ! strings
        cff%gsubrs = p
        priv_size = 0
        priv_off = 0
        cstype = 2
        do while (top < top_end)
            call dict_entry(data, top, top_end, ops, nops, op)
            select case (op)
            case (17)
                if (nops >= 1) cff%charstrings = table + nint(ops(1))
            case (18)
                if (nops >= 2) then
                    priv_size = nint(ops(1))
                    priv_off = nint(ops(2))
                end if
            case (1206)
                if (nops >= 1) cstype = nint(ops(1))
            case (1236)
                if (nops >= 1) cff%fdarray = table + nint(ops(1))
            case (1237)
                if (nops >= 1) cff%fdselect = table + nint(ops(1))
            end select
        end do
        if (cff%charstrings == table .or. cstype /= 2) return
        cff%private_off = priv_off
        cff%private_size = priv_size
        cff%ok = .true.
    end subroutine cff_open

    subroutine read_private(data, table, off, length, subrs, zones)
        !! A private dict: its local subroutines' INDEX (0 when it has none) and
        !! its alignment zones.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table, off, length
        integer, intent(out) :: subrs
        type(cff_zones_t), intent(out) :: zones
        real(dp) :: ops(MAX_STACK)
        integer :: nops, op, p
        subrs = 0
        p = table + off
        do while (p < table + off + length)
            call dict_entry(data, p, table + off + length, ops, nops, op)
            if (nops == 0) cycle
            select case (op)
            case (19); subrs = table + off + nint(ops(1))
            case (6); call edges(zones%blue, zones%n_blue)
            case (7); call edges(zones%other, zones%n_other)
            case (8); call edges(zones%family, zones%n_family)
            case (9); call edges(zones%family_other, zones%n_family_other)
            case (1209); zones%scale = nint(ops(1) * 65536, int64)
            case (1210); zones%shift = nint(ops(1))
            case (1211); zones%fuzz = nint(ops(1))
            case (1217); zones%language_group = nint(ops(1))
            end select
        end do
    contains
        subroutine edges(list, n)
            !! The operands, each given as its distance from the one before.
            integer, intent(inout) :: list(:)
            integer, intent(out) :: n
            integer :: k
            n = min(nops, size(list))
            do k = 1, n
                list(k) = nint(sum(ops(1:k)))
            end do
        end subroutine edges
    end subroutine read_private

    subroutine glyph_private(data, cff, g, subrs, zones)
        !! The private dict of glyph g: the font's, or in a CID-keyed font that
        !! of the font dict FDSelect gives it.
        integer(int8), intent(in) :: data(:)
        type(cff_t), intent(in) :: cff
        integer, intent(in) :: g
        integer, intent(out) :: subrs
        type(cff_zones_t), intent(out) :: zones
        integer :: fd, fmt, n, k, first, next, a, b, top, nops, op, psize, poff
        real(dp) :: ops(MAX_STACK)
        subrs = 0
        if (cff%fdarray == 0 .or. cff%fdselect == 0) then
            if (cff%private_size > 0) &
                call read_private(data, cff%base, cff%private_off, cff%private_size, subrs, zones)
            return
        end if
        fmt = tt_byte(data, cff%fdselect)
        fd = 0
        if (fmt == 0) then
            fd = tt_byte(data, cff%fdselect + 1 + g)
        else if (fmt == 3) then
            n = tt_ushort(data, cff%fdselect + 1)
            do k = 0, n - 1
                first = tt_ushort(data, cff%fdselect + 3 + 3 * k)
                next = tt_ushort(data, cff%fdselect + 3 + 3 * (k + 1))
                if (g >= first .and. g < next) then
                    fd = tt_byte(data, cff%fdselect + 5 + 3 * k)
                    exit
                end if
            end do
        end if
        call index_item(data, cff%fdarray, fd, a, b)
        if (b <= a) return
        psize = 0
        poff = 0
        top = a
        do while (top < b)
            call dict_entry(data, top, b, ops, nops, op)
            if (op == 18 .and. nops >= 2) then
                psize = nint(ops(1))
                poff = nint(ops(2))
            end if
        end do
        if (psize > 0) call read_private(data, cff%base, poff, psize, subrs, zones)
    end subroutine glyph_private

    subroutine cff_glyph_shape(data, cff, g, v, nv, scale)
        !! The outline of glyph g as moves, lines and cubic curves in font
        !! units, or with `scale` (16.16, from font units to 26.6) hinted, in 26.6.
        integer(int8), intent(in) :: data(:)
        type(cff_t), intent(in) :: cff
        integer, intent(in) :: g
        type(tt_vertex_t), allocatable, intent(out) :: v(:)
        integer, intent(out) :: nv
        integer(int64), intent(in), optional :: scale
        type(cff_zones_t) :: zones
        type(cff_hints_t), allocatable :: hints
        integer(int64) :: per_unit
        logical :: active(96), new_mask
        integer :: a, b, subrs, nstems, sp, first
        real(dp) :: stack(MAX_STACK), x, y, sx, sy
        logical :: open, width_done, done
        allocate (v(64))
        nv = 0
        if (.not. cff%ok) return
        call index_item(data, cff%charstrings, g, a, b)
        if (b <= a) return
        call glyph_private(data, cff, g, subrs, zones)
        active = .true.
        new_mask = .true.
        if (present(scale)) then
            per_unit = (scale + 32) / 64
            allocate (hints)
            call hints_start(hints, zones, per_unit)
        end if
        nstems = 0
        sp = 0
        x = 0.0_dp
        y = 0.0_dp
        sx = 0.0_dp
        sy = 0.0_dp
        open = .false.
        width_done = .false.
        done = .false.
        call run(a, b, 0)
        call close_path()
    contains
        recursive subroutine run(start, end, depth)
            integer, intent(in) :: start, end, depth
            integer :: p, b0, op, k, i, s0, s1, n
            real(dp) :: dx1, dy1, d6(6)
            type(map_t), allocatable :: counters
            if (depth > MAX_DEPTH) return
            p = start
            do while (p < end .and. .not. done)
                b0 = tt_byte(data, p)
                if (b0 >= 32 .or. b0 == 28) then
                    call push(number(p))
                    cycle
                end if
                p = p + 1
                op = b0
                if (b0 == 12) then
                    op = 1200 + tt_byte(data, p)
                    p = p + 1
                end if
                select case (op)
                case (1, 3, 18, 23)                     ! hstem, vstem, hstemhm, vstemhm
                    call take_width(mod(sp, 2) == 1)
                    nstems = nstems + sp / 2
                    if (allocated(hints) .and. (op == 1 .or. op == 18)) then
                        do i = 2, sp, 2
                            call hints_stem(hints, fixed(sum(stack(1:i - 1))), fixed(sum(stack(1:i))))
                        end do
                    end if
                    sp = 0
                case (19, 20)                           ! hintmask, cntrmask
                    call take_width(mod(sp, 2) == 1)
                    nstems = nstems + sp / 2
                    sp = 0
                    if (allocated(hints)) then
                        do i = 1, min(nstems, size(active))
                            active(i) = btest(tt_byte(data, p + (i - 1) / 8), 7 - mod(i - 1, 8))
                        end do
                        if (op == 19) then
                            new_mask = .true.
                        else ! stems that keep their distances: placed before all others
                            allocate (counters)
                            call hints_map_for(hints, active, counters)
                            deallocate (counters)
                            active = .true.
                        end if
                    end if
                    p = p + (nstems + 7) / 8
                case (21)                               ! rmoveto
                    call take_width(sp > 2)
                    call move(stack(sp - 1), stack(sp))
                    sp = 0
                case (22)                               ! hmoveto
                    call take_width(sp > 1)
                    call move(stack(sp), 0.0_dp)
                    sp = 0
                case (4)                                ! vmoveto
                    call take_width(sp > 1)
                    call move(0.0_dp, stack(sp))
                    sp = 0
                case (5)                                ! rlineto
                    do i = 1, sp - 1, 2
                        call line(stack(i), stack(i + 1))
                    end do
                    sp = 0
                case (6, 7)                             ! hlineto, vlineto: alternating
                    do i = 1, sp
                        if (mod(i + merge(0, 1, op == 6), 2) == 1) then
                            call line(stack(i), 0.0_dp)
                        else
                            call line(0.0_dp, stack(i))
                        end if
                    end do
                    sp = 0
                case (8)                                ! rrcurveto
                    do i = 1, sp - 5, 6
                        call curve(stack(i:i + 5))
                    end do
                    sp = 0
                case (24)                               ! rcurveline
                    i = 1
                    do while (i + 5 <= sp - 2)
                        call curve(stack(i:i + 5))
                        i = i + 6
                    end do
                    if (i + 1 <= sp) call line(stack(i), stack(i + 1))
                    sp = 0
                case (25)                               ! rlinecurve
                    i = 1
                    do while (i + 1 <= sp - 6)
                        call line(stack(i), stack(i + 1))
                        i = i + 2
                    end do
                    if (i + 5 <= sp) call curve(stack(i:i + 5))
                    sp = 0
                case (26)                               ! vvcurveto
                    i = 1
                    dx1 = 0.0_dp
                    if (mod(sp, 2) == 1) then
                        dx1 = stack(1)
                        i = 2
                    end if
                    do while (i + 3 <= sp)
                        call curve([dx1, stack(i), stack(i + 1), stack(i + 2), 0.0_dp, stack(i + 3)])
                        dx1 = 0.0_dp
                        i = i + 4
                    end do
                    sp = 0
                case (27)                               ! hhcurveto
                    i = 1
                    dy1 = 0.0_dp
                    if (mod(sp, 2) == 1) then
                        dy1 = stack(1)
                        i = 2
                    end if
                    do while (i + 3 <= sp)
                        call curve([stack(i), dy1, stack(i + 1), stack(i + 2), stack(i + 3), 0.0_dp])
                        dy1 = 0.0_dp
                        i = i + 4
                    end do
                    sp = 0
                case (30, 31)                           ! vhcurveto, hvcurveto
                    i = 1
                    k = merge(1, 0, op == 31)           ! 1: this curve starts horizontal
                    do while (i + 3 <= sp)
                        n = 0
                        if (sp - (i + 3) == 1) n = 1    ! the last curve's extra coordinate
                        if (k == 1) then
                            d6 = [stack(i), 0.0_dp, stack(i + 1), stack(i + 2), 0.0_dp, stack(i + 3)]
                            if (n == 1) d6(5) = stack(i + 4)
                        else
                            d6 = [0.0_dp, stack(i), stack(i + 1), stack(i + 2), stack(i + 3), 0.0_dp]
                            if (n == 1) d6(6) = stack(i + 4)
                        end if
                        call curve(d6)
                        k = 1 - k
                        i = i + 4 + n
                    end do
                    sp = 0
                case (10, 29)                           ! callsubr, callgsubr
                    if (sp < 1) return
                    k = nint(stack(sp))
                    sp = sp - 1
                    if (op == 10) then
                        if (subrs == 0) return
                        call index_item(data, subrs, k + bias(tt_ushort(data, subrs)), s0, s1)
                    else
                        call index_item(data, cff%gsubrs, k + bias(tt_ushort(data, cff%gsubrs)), s0, s1)
                    end if
                    if (s1 > s0) call run(s0, s1, depth + 1)
                case (11)                               ! return
                    return
                case (14)                               ! endchar
                    call take_width(sp == 1 .or. sp == 5)
                    done = .true.
                    return
                case (1235)                             ! flex
                    if (sp >= 12) then
                        call curve(stack(1:6))
                        call curve(stack(7:12))
                    end if
                    sp = 0
                case (1234)                             ! hflex
                    if (sp >= 7) then
                        call curve([stack(1), 0.0_dp, stack(2), stack(3), stack(4), 0.0_dp])
                        call curve([stack(5), 0.0_dp, stack(6), -stack(3), stack(7), 0.0_dp])
                    end if
                    sp = 0
                case (1236)                             ! hflex1
                    if (sp >= 9) then
                        call curve([stack(1), stack(2), stack(3), stack(4), stack(5), 0.0_dp])
                        call curve([stack(6), 0.0_dp, stack(7), stack(8), stack(9), &
                            -(stack(2) + stack(4) + stack(8))])
                    end if
                    sp = 0
                case (1237)                             ! flex1
                    if (sp >= 11) then
                        dx1 = sum(stack(1:9:2))
                        dy1 = sum(stack(2:10:2))
                        call curve(stack(1:6))
                        if (abs(dx1) > abs(dy1)) then
                            call curve([stack(7), stack(8), stack(9), stack(10), stack(11), -dy1])
                        else
                            call curve([stack(7), stack(8), stack(9), stack(10), -dx1, stack(11)])
                        end if
                    end if
                    sp = 0
                case default
                    sp = 0
                end select
            end do
        end subroutine run

        real(dp) function number(p) result(val)
            integer, intent(inout) :: p
            integer :: b0, b1
            b0 = tt_byte(data, p)
            if (b0 == 28) then
                val = real(signed16(tt_ushort(data, p + 1)), dp)
                p = p + 3
            else if (b0 == 255) then
                val = real(signed32(tt_ulong(data, p + 1)), dp) / 65536.0_dp
                p = p + 5
            else if (b0 <= 246) then
                val = real(b0 - 139, dp)
                p = p + 1
            else if (b0 <= 250) then
                b1 = tt_byte(data, p + 1)
                val = real((b0 - 247) * 256 + b1 + 108, dp)
                p = p + 2
            else
                b1 = tt_byte(data, p + 1)
                val = real(-(b0 - 251) * 256 - b1 - 108, dp)
                p = p + 2
            end if
        end function number

        subroutine push(val)
            real(dp), intent(in) :: val
            if (sp < MAX_STACK) then
                sp = sp + 1
                stack(sp) = val
            end if
        end subroutine push

        subroutine take_width(has)
            !! The advance width the first stack operand may carry is dropped
            !! (hmtx holds the advances).
            logical, intent(in) :: has
            if (width_done) return
            width_done = .true.
            if (has .and. sp > 0) then
                stack(1:sp - 1) = stack(2:sp)
                sp = sp - 1
            end if
        end subroutine take_width

        subroutine move(dx, dy)
            real(dp), intent(in) :: dx, dy
            call close_path()
            x = x + dx
            y = y + dy
            sx = x
            sy = y
            call add(TT_VMOVE, x, y, 0.0_dp, 0.0_dp)
            first = nv
            open = .true.
        end subroutine move

        subroutine line(dx, dy)
            real(dp), intent(in) :: dx, dy
            x = x + dx
            y = y + dy
            call add(TT_VLINE, x, y, 0.0_dp, 0.0_dp)
        end subroutine line

        subroutine curve(d)
            !! A cubic from the pen by relative control points.
            real(dp), intent(in) :: d(6)
            real(dp) :: p1(2), p2(2), p3(2)
            p1 = [x, y] + d(1:2)
            p2 = p1 + d(3:4)
            p3 = p2 + d(5:6)
            call add(TT_VCUBIC, p3(1), p3(2), p1(1), p1(2), p2(1), p2(2))
            x = p3(1)
            y = p3(2)
        end subroutine curve

        subroutine close_path()
            logical :: at_start
            if (.not. open) return
            open = .false.
            at_start = abs(x - sx) <= 1.0e-9_dp .and. abs(y - sy) <= 1.0e-9_dp
            if (at_start .and. .not. allocated(hints)) return
            ! The stems may have changed on the way, or for the next contour:
            ! a hinted contour ends on the very point it began with.
            if (.not. at_start .or. v(nv)%vtype /= TT_VLINE) then
                if (at_start .and. v(nv)%x == v(first)%x .and. v(nv)%y == v(first)%y) return
                call add(TT_VLINE, sx, sy, 0.0_dp, 0.0_dp, closing=.true.)
            end if
            v(nv)%x = v(first)%x
            v(nv)%y = v(first)%y
        end subroutine close_path

        subroutine add(kind, px, py, cx, cy, cx1, cy1, closing)
            integer, intent(in) :: kind
            real(dp), intent(in) :: px, py, cx, cy
            real(dp), intent(in), optional :: cx1, cy1
            logical, intent(in), optional :: closing
            type(tt_vertex_t), allocatable :: more(:)
            if (nv == size(v)) then
                allocate (more(2 * nv))
                more(1:nv) = v(1:nv)
                call move_alloc(more, v)
            end if
            nv = nv + 1
            v(nv)%vtype = kind
            if (allocated(hints)) then
                if (new_mask .and. .not. present(closing)) then
                    call hints_use(hints, active)
                    new_mask = .false.
                end if
                v(nv)%x = across(px)
                v(nv)%y = up(py)
                v(nv)%cx = across(cx)
                v(nv)%cy = up(cy)
                v(nv)%cx1 = 0
                v(nv)%cy1 = 0
                if (present(cx1)) v(nv)%cx1 = across(cx1)
                if (present(cy1)) v(nv)%cy1 = up(cy1)
                return
            end if
            v(nv)%x = nint(px)
            v(nv)%y = nint(py)
            v(nv)%cx = nint(cx)
            v(nv)%cy = nint(cy)
            v(nv)%cx1 = 0
            v(nv)%cy1 = 0
            if (present(cx1)) v(nv)%cx1 = nint(cx1)
            if (present(cy1)) v(nv)%cy1 = nint(cy1)
        end subroutine add

        integer function across(c)
            !! A hinted outline's x, 26.6, rounded down as FreeType does.
            real(dp), intent(in) :: c
            across = int(shifta((fixed(c) * per_unit + 32768) / 65536, 10))
        end function across

        integer function up(c)
            real(dp), intent(in) :: c
            up = int(shifta(hints_y(hints, fixed(c)), 10))
        end function up

        pure integer(int64) function fixed(c)
            real(dp), intent(in) :: c
            fixed = nint(c * 65536, int64)
        end function fixed
    end subroutine cff_glyph_shape

    pure integer function bias(n)
        integer, intent(in) :: n
        if (n < 1240) then
            bias = 107
        else if (n < 33900) then
            bias = 1131
        else
            bias = 32768
        end if
    end function bias

    pure integer function signed16(u)
        integer, intent(in) :: u
        signed16 = u
        if (u >= 32768) signed16 = u - 65536
    end function signed16

    pure integer function signed32(u)
        integer, intent(in) :: u
        signed32 = u
    end function signed32

    integer function offset_at(data, p, size) result(v)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p, size
        integer :: k
        v = 0
        do k = 0, size - 1
            v = v * 256 + tt_byte(data, p + k)
        end do
    end function offset_at

    subroutine index_item(data, p, k, a, b)
        !! Bytes a (inclusive) to b (exclusive) of item k (from 0) of the INDEX at p.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p, k
        integer, intent(out) :: a, b
        integer :: count, osz, data0
        a = 0
        b = 0
        if (p <= 0) return
        count = tt_ushort(data, p)
        if (k < 0 .or. k >= count) return
        osz = tt_byte(data, p + 2)
        if (osz < 1 .or. osz > 4) return
        data0 = p + 3 + (count + 1) * osz - 1
        a = data0 + offset_at(data, p + 3 + k * osz, osz)
        b = data0 + offset_at(data, p + 3 + (k + 1) * osz, osz)
        if (a < 0 .or. b > size(data) .or. b < a) then
            a = 0
            b = 0
        end if
    end subroutine index_item

    integer function index_end(data, p) result(e)
        !! The first byte after the INDEX at p.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p
        integer :: count, osz
        count = tt_ushort(data, p)
        if (count == 0) then
            e = p + 2
            return
        end if
        osz = tt_byte(data, p + 2)
        e = p + 3 + (count + 1) * osz - 1 + offset_at(data, p + 3 + count * osz, osz)
    end function index_end

    subroutine dict_entry(data, p, end, ops, nops, op)
        !! The operands and operator of the DICT entry at p (12 x as 1200 + x).
        integer(int8), intent(in) :: data(:)
        integer, intent(inout) :: p
        integer, intent(in) :: end
        real(dp), intent(out) :: ops(:)
        integer, intent(out) :: nops, op
        character(2), parameter :: DIGITS(0:15) = [character(2) :: "0", "1", "2", "3", "4", "5", &
            "6", "7", "8", "9", ".", "E", "E-", "", "-", ""]
        character(64) :: text
        integer :: b0, b1, ios
        nops = 0
        op = -1
        do while (p < end)
            b0 = tt_byte(data, p)
            if (b0 <= 21) then
                p = p + 1
                op = b0
                if (b0 == 12) then
                    op = 1200 + tt_byte(data, p)
                    p = p + 1
                end if
                return
            end if
            nops = min(nops + 1, size(ops))
            if (b0 == 28) then
                ops(nops) = real(signed16(tt_ushort(data, p + 1)), dp)
                p = p + 3
            else if (b0 == 29) then
                ops(nops) = real(tt_ulong(data, p + 1), dp)
                p = p + 5
            else if (b0 == 30) then
                p = p + 1
                text = ""
                do while (p < end)                      ! a decimal number, two digits a byte
                    b1 = tt_byte(data, p)
                    p = p + 1
                    text = trim(text) // trim(DIGITS(ishft(b1, -4))) // DIGITS(iand(b1, 15))
                    if (iand(b1, 15) == 15 .or. ishft(b1, -4) == 15) exit
                end do
                read (text, *, iostat=ios) ops(nops)
                if (ios /= 0) ops(nops) = 0.0_dp
            else if (b0 >= 32 .and. b0 <= 246) then
                ops(nops) = real(b0 - 139, dp)
                p = p + 1
            else if (b0 >= 247 .and. b0 <= 250) then
                ops(nops) = real((b0 - 247) * 256 + tt_byte(data, p + 1) + 108, dp)
                p = p + 2
            else if (b0 >= 251 .and. b0 <= 254) then
                ops(nops) = real(-(b0 - 251) * 256 - tt_byte(data, p + 1) - 108, dp)
                p = p + 2
            else
                p = p + 1
            end if
        end do
    end subroutine dict_entry

end module fortfont_cff
