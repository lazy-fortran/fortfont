module fortfont_find
    !! Installed fonts without fontconfig: the font folders (or those named in
    !! FORTFONT_PATH, separated by ':') are scanned once,
    !! only the headers of each file are read (table directory, name, OS/2 and
    !! bitmap strike sizes), and the result is kept in a cache file. As long as
    !! no folder has changed since, only the folders are looked at, not the
    !! files. Else the cache is refreshed for files that appeared or whose size
    !! changed. A file that is overwritten in its place leaves its folder as it
    !! is and needs font_index_rebuild.
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: folder_create, folder_list, system_name, KIND_FOLDER, KIND_LINK, file_t, &
        file_info_t, file_info, file_open, file_close, file_write_all, OPEN_READ, file_read_all
    use fortfont_files, only: read_bytes
    implicit none
    private
    public :: font_entry_t, font_find, font_index, font_index_rebuild, font_index_refresh, font_substitutes, font_find_office

    type :: font_entry_t
        ! `family` is the typographic family (name 16, else 1), `legacy` the
        ! family of name 1, which Word names and which groups only regular,
        ! bold and italic (Aptos Display has family Aptos, legacy Aptos Display).
        character(len=:), allocatable :: path, family, style, legacy
        ! family and legacy family in lower case, to compare names fast
        character(len=:), allocatable :: lfamily, llegacy
        integer :: face = 0, weight = 400, size = 0
        logical :: italic = .false.
        integer, allocatable :: ppems(:) ! bitmap strike sizes; empty for outline fonts
        logical :: outlines = .true.
    end type font_entry_t

    type :: folders_t
        !! What was looked through, and when each folder had changed last.
        character(len=:), allocatable :: key ! the settings that name the folders
        integer :: n = 0
        character(len=1024), allocatable :: path(:)
        integer(int64), allocatable :: time(:) ! ABSENT: there is no such folder
    end type folders_t
    integer(int64), parameter :: ABSENT = -1

    type(font_entry_t), allocatable, save :: fonts(:)
    logical, save :: loaded = .false.

    ! lookups answered before: layouts ask for the same few fonts many times
    type :: answer_t
        character(len=:), allocatable :: family, style, path, matched
        integer :: pixel_size = 0, face = 0
        logical :: exact = .false.
    end type answer_t
    type(answer_t), allocatable, save :: answers(:)
    integer, save :: n_answers = 0
    character(*), parameter :: CACHE_VERSION = "fortfont-index 5"

contains

    subroutine font_find(family, style, pixel_size, path, face, matched, exact)
        !! The installed font of `family` (case-insensitive) closest to `style`
        !! (weight and slant), with a bitmap strike of `pixel_size` preferred
        !! when given; `path` is empty when no font has this family. Without a
        !! pixel size only outline fonts qualify.
        !! "sans-serif" and "monospace" name the system's default families, and
        !! "*" stands for any beginning: "* Nerd Font".
        character(*), intent(in) :: family, style
        integer, intent(in) :: pixel_size
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: face
        character(len=:), allocatable, intent(out), optional :: matched
        ! whether the font found has the slant asked for (a missing weight is
        ! drawn from the family's nearest, as PowerPoint emboldens Calibri
        ! Light)
        logical, intent(out), optional :: exact
        logical :: hit
        character(*), parameter :: SANS(6) = [character(16) :: "Noto Sans", "DejaVu Sans", &
            "Liberation Sans", "Segoe UI", "Helvetica Neue", "Arial"]
        character(*), parameter :: MONO(6) = [character(16) :: "Noto Sans Mono", &
            "DejaVu Sans Mono", "Liberation Mono", "Cascadia Mono", "Menlo", "Consolas"]
        integer :: k
        type(answer_t), allocatable :: grown(:)
        character(len=:), allocatable :: found
        path = ""
        face = 0
        found = ""
        if (present(matched)) matched = ""
        if (present(exact)) exact = .false.
        hit = .false.
        call font_index()
        do k = 1, n_answers
            if (answers(k)%pixel_size /= pixel_size) cycle
            if (answers(k)%family /= family .or. answers(k)%style /= style) cycle
            path = answers(k)%path
            face = answers(k)%face
            if (present(matched)) matched = answers(k)%matched
            if (present(exact)) exact = answers(k)%exact
            return
        end do
        call lookup()
        if (present(matched)) matched = found
        if (present(exact)) exact = hit
        if (.not. allocated(answers)) allocate (answers(32))
        if (n_answers == size(answers)) then
            allocate (grown(2 * n_answers))
            grown(1:n_answers) = answers(1:n_answers)
            call move_alloc(grown, answers)
        end if
        n_answers = n_answers + 1
        answers(n_answers) = answer_t(family=family, style=style, path=path, matched=found, &
            pixel_size=pixel_size, face=face, exact=hit)
    contains
        subroutine lookup()
        select case (lower(trim(family)))
        case ("sans-serif", "sans")
            do k = 1, size(SANS)
                call best(trim(SANS(k)))
                if (len(path) > 0) return
            end do
        case ("monospace", "mono")
            do k = 1, size(MONO)
                call best(trim(MONO(k)))
                if (len(path) > 0) return
            end do
        case default
            call best(trim(family))
        end select
        end subroutine lookup

        subroutine best(name)
            character(*), intent(in) :: name
            integer :: k, score, top, want_weight
            logical :: want_italic
            character(len=:), allocatable :: key
            call style_wanted(style, want_weight, want_italic)
            key = lower(name)
            top = huge(1)
            do k = 1, size(fonts)
                if (.not. allocated(fonts(k)%lfamily)) then
                    fonts(k)%lfamily = lower(fonts(k)%family)
                    fonts(k)%llegacy = lower(fonts(k)%legacy)
                end if
                if (index(key, "*") == 1) then
                    if (len(fonts(k)%lfamily) < len(key)) cycle
                    if (fonts(k)%lfamily(len(fonts(k)%lfamily) - len(key) + 2:) /= key(2:)) cycle
                else if (fonts(k)%lfamily /= key .and. fonts(k)%llegacy /= key) then
                    cycle
                end if
                ! a request for any size needs a scalable font, not monochrome bitmaps
                if (pixel_size == 0 .and. .not. fonts(k)%outlines) cycle
                score = abs(fonts(k)%weight - want_weight)
                if (fonts(k)%llegacy /= key) score = score + 2
                if (fonts(k)%italic .neqv. want_italic) score = score + 1000
                if (lower(fonts(k)%style) /= lower(trim(style))) score = score + 1
                if (pixel_size > 0 .and. size(fonts(k)%ppems) > 0) then
                    if (.not. any(fonts(k)%ppems == pixel_size)) score = score + 10000 + &
                        minval(abs(fonts(k)%ppems - pixel_size))
                end if
                if (score < top) then
                    top = score
                    path = fonts(k)%path
                    face = fonts(k)%face
                    found = fonts(k)%family
                    hit = fonts(k)%italic .eqv. want_italic
                end if
            end do
        end subroutine best
    end subroutine font_find

    function font_substitutes(family) result(list)
        !! Installed families that stand in for an office family missing on
        !! the system, metric-compatible ones first (Carlito for Calibri,
        !! Caladea for Cambria, Selawik for Segoe UI, Liberation for Arial,
        !! Times New Roman and Courier New, the URW clones for Book Antiqua
        !! (Palatino), Century Schoolbook and Century Gothic (Avant Garde),
        !! Noto CJK for the Chinese, Japanese
        !! and Korean fonts of Windows and macOS, whose ideographs are as wide);
        !! none for other families.
        character(*), intent(in) :: family
        character(len=24), allocatable :: list(:)
        select case (lower(trim(family)))
        case ("calibri", "calibri light", "aptos", "aptos display")
            list = [character(len=24) :: "Carlito"]
            ! documents of LibreOffice on systems with the Microsoft fonts
        case ("carlito")
            list = [character(len=24) :: "Calibri"]
        case ("caladea")
            list = [character(len=24) :: "Cambria"]
        case ("liberation sans", "arimo", "nimbus sans", "nimbus sans l")
            list = [character(len=24) :: "Arial", "Liberation Sans"]
        case ("liberation serif", "tinos", "nimbus roman", "nimbus roman no9 l")
            list = [character(len=24) :: "Times New Roman", "Liberation Serif"]
        case ("liberation mono", "cousine", "nimbus mono ps", "nimbus mono l")
            list = [character(len=24) :: "Courier New", "Liberation Mono"]
        case ("liberation sans narrow")
            list = [character(len=24) :: "Arial Narrow"]
        case ("selawik")
            list = [character(len=24) :: "Segoe UI"]
        case ("p052", "tex gyre pagella")
            list = [character(len=24) :: "Palatino Linotype", "Book Antiqua"]
        case ("c059", "tex gyre schola")
            list = [character(len=24) :: "Century Schoolbook"]
        case ("urw gothic", "tex gyre adventor")
            list = [character(len=24) :: "Century Gothic"]
        case ("cambria", "cambria math")
            list = [character(len=24) :: "Caladea"]
        case ("segoe ui", "segoe ui light", "segoe ui semibold")
            list = [character(len=24) :: "Selawik", "Liberation Sans"]
        case ("arial", "tahoma", "verdana")
            list = [character(len=24) :: "Liberation Sans", "Nimbus Sans"]
            ! names of Arial and Times New Roman in other systems, which Windows
            ! maps to them (FontSubstitutes)
        case ("arialmt", "arial unicode ms", "helvetica")
            list = [character(len=24) :: "Arial", "Liberation Sans", "Nimbus Sans"]
        case ("arial narrow", "helvetica narrow")
            list = [character(len=24) :: "Liberation Sans Narrow", "Nimbus Sans Narrow"]
        case ("times new roman", "georgia", "garamond")
            list = [character(len=24) :: "Liberation Serif"]
        case ("timesnewromanpsmt", "times", "tms rmn")
            list = [character(len=24) :: "Times New Roman", "Liberation Serif"]
        case ("book antiqua", "palatino linotype", "palatino")
            list = [character(len=24) :: "P052", "TeX Gyre Pagella"]
        case ("century schoolbook", "century", "new century schoolbook")
            list = [character(len=24) :: "C059", "TeX Gyre Schola", "Century"]
        case ("century gothic", "avant garde", "itc avant garde gothic")
            list = [character(len=24) :: "URW Gothic", "TeX Gyre Adventor"]
        case ("monotype corsiva", "zapf chancery", "itc zapf chancery")
            list = [character(len=24) :: "Z003", "TeX Gyre Chorus"]
        case ("courier new", "consolas", "lucida console")
            list = [character(len=24) :: "Liberation Mono"]
        case ("courier")
            list = [character(len=24) :: "Courier New", "Liberation Mono"]
        case ("simsun", "nsimsun", "simsun-extb", "宋体", "新宋体", "simfang", "fangsong", "仿宋", &
                "仿宋_gb2312", "kaiti", "楷体", "楷体_gb2312", "stsong", "华文宋体", "songti sc", "stkaiti")
            list = [character(len=24) :: "Noto Serif CJK SC", "Noto Sans CJK SC"]
        case ("simhei", "黑体", "microsoft yahei", "微软雅黑", "msyh", "dengxian", "等线", &
                "dengxian light", "等线 light", "pingfang sc", "heiti sc", "stheiti", "华文黑体")
            list = [character(len=24) :: "Noto Sans CJK SC", "Noto Serif CJK SC"]
        case ("pmingliu", "mingliu", "新細明體", "細明體", "pmingliu-extb", "mingliu-extb", "dfkai-sb", "標楷體")
            list = [character(len=24) :: "Noto Serif CJK TC", "Noto Sans CJK TC"]
        case ("microsoft jhenghei", "微軟正黑體", "pingfang tc", "heiti tc")
            list = [character(len=24) :: "Noto Sans CJK TC", "Noto Serif CJK TC"]
        case ("ms mincho", "ms pmincho", "ｍｓ 明朝", "ｍｓ ｐ明朝", "yu mincho", "游明朝", &
                "hiragino mincho pron")
            list = [character(len=24) :: "Noto Serif CJK JP", "Noto Sans CJK JP"]
        case ("ms gothic", "ms pgothic", "ms ui gothic", "ｍｓ ゴシック", "ｍｓ ｐゴシック", "meiryo", &
                "meiryo ui", "メイリオ", "yu gothic", "游ゴシック", "hiragino sans", "hiragino kaku gothic pron")
            list = [character(len=24) :: "Noto Sans CJK JP", "Noto Serif CJK JP"]
        case ("batang", "batangche", "바탕", "바탕체", "gungsuh", "궁서")
            list = [character(len=24) :: "Noto Serif CJK KR", "Noto Sans CJK KR"]
        case ("malgun gothic", "맑은 고딕", "gulim", "굴림", "gulimche", "dotum", "돋움", "dotumche", &
                "apple sd gothic neo")
            list = [character(len=24) :: "Noto Sans CJK KR", "Noto Serif CJK KR"]
        case default
            ! the many cuts of Helvetica (Helvetica Neue, HelveticaNeueLT Std Lt,
            ! ...), which PowerPoint and Word draw in Arial where missing
            if (index(lower(trim(family)), "helvetica") == 1) then
                if (index(lower(family), "narrow") > 0 .or. index(lower(family), "cond") > 0) then
                    list = [character(len=24) :: "Arial Narrow", "Liberation Sans Narrow", "Nimbus Sans Narrow"]
                else
                    list = [character(len=24) :: "Arial", "Liberation Sans", "Nimbus Sans"]
                end if
            else if (index(lower(family), "narrow") > 0 .or. index(lower(family), "condensed") > 0 .or. &
                index(lower(family), " cond") > 0 .or. index(lower(trim(family)), "tw cen mt") == 1) then
                ! a narrow or condensed cut (Tw Cen MT is narrow throughout):
                ! a narrow sans keeps its lines
                list = [character(len=24) :: "Arial Narrow", "Liberation Sans Narrow", "Nimbus Sans Narrow", &
                    "DejaVu Sans Condensed"]
            else
                allocate (list(0))
            end if
        end select
    end function font_substitutes

    subroutine font_find_office(family, style, path, face, used)
        !! The font that draws office `family`: the family itself where it is
        !! installed, else its first installed substitute, else the default
        !! sans-serif or monospace family; `used` names the family found
        !! ("" with an empty `path` when no font is installed at all).
        character(*), intent(in) :: family, style
        character(len=:), allocatable, intent(out) :: path, used
        integer, intent(out) :: face
        character(len=24), allocatable :: subs(:)
        character(len=:), allocatable :: generic, sub_path
        integer :: k, sub_face
        logical :: exact
        used = family
        call font_find(family, style, 0, path, face, exact=exact)
        subs = font_substitutes(family)
        if (len(path) > 0) then
            ! a family installed without the italic asked for (one cut
            ! copied from elsewhere): a substitute that has it
            if (exact) return
            do k = 1, size(subs)
                call font_find(trim(subs(k)), style, 0, sub_path, sub_face, exact=exact)
                if (len(sub_path) == 0 .or. .not. exact) cycle
                path = sub_path
                face = sub_face
                used = trim(subs(k))
                return
            end do
            return
        end if
        do k = 1, size(subs)
            used = trim(subs(k))
            call font_find(used, style, 0, path, face)
            if (len(path) > 0) return
        end do
        generic = "sans-serif"
        if (index(lower(family), "mono") > 0 .or. index(lower(family), "courier") > 0 .or. &
            index(lower(family), "consol") > 0) generic = "monospace"
        used = generic
        call font_find(generic, style, 0, path, face)
        if (len(path) == 0) call font_find(generic, "", 0, path, face)
        if (len(path) == 0) used = ""
    end subroutine font_find_office

    subroutine style_wanted(style, weight, italic)
        character(*), intent(in) :: style
        integer, intent(out) :: weight
        logical, intent(out) :: italic
        character(len=:), allocatable :: s
        s = lower(trim(style))
        italic = index_of(s, "italic") > 0 .or. index_of(s, "oblique") > 0
        weight = 400
        if (index_of(s, "thin") > 0) weight = 100
        if (index_of(s, "extralight") > 0 .or. index_of(s, "ultralight") > 0) weight = 200
        if (index_of(s, "light") > 0 .and. weight == 400) weight = 300
        if (index_of(s, "medium") > 0) weight = 500
        if (index_of(s, "semibold") > 0 .or. index_of(s, "demibold") > 0) weight = 600
        if (index_of(s, "bold") > 0 .and. weight == 400) weight = 700
        if (index_of(s, "extrabold") > 0 .or. index_of(s, "ultrabold") > 0) weight = 800
        if (index_of(s, "black") > 0 .or. index_of(s, "heavy") > 0) weight = 900
    end subroutine style_wanted

    pure integer function index_of(s, sub)
        character(*), intent(in) :: s, sub
        index_of = index(s, sub)
    end function index_of

    subroutine font_index()
        !! The index of installed fonts, from the cache when it is current.
        character(len=:), allocatable :: files(:)
        integer, allocatable :: sizes(:), slot(:), next(:)
        type(font_entry_t), allocatable :: cached(:), fresh(:)
        type(folders_t) :: known, folders
        integer :: k, j, h, nslots, n
        logical :: hit
        if (loaded) return
        call read_cache(cached, known)
        if (is_current(known)) then
            if (allocated(fonts)) deallocate (fonts)
            call move_alloc(cached, fonts)
            loaded = .true.
            return
        end if
        call list_font_files(files, sizes, folders)
        ! Cached entries chained by a hash of their path (several faces share one).
        nslots = 2 * size(cached) + 1
        allocate (slot(0:nslots - 1), next(size(cached)))
        slot = 0
        do j = 1, size(cached)
            h = modulo(hash(cached(j)%path), nslots)
            next(j) = slot(h)
            slot(h) = j
        end do
        allocate (fresh(4 * size(files) + 16))
        n = 0
        do k = 1, size(files)
            hit = .false.
            j = slot(modulo(hash(trim(files(k))), nslots))
            do while (j > 0)
                if (cached(j)%path == trim(files(k)) .and. cached(j)%size == sizes(k)) then
                    call push(cached(j))
                    hit = .true.
                end if
                j = next(j)
            end do
            if (hit) cycle
            call read_font_headers(trim(files(k)), sizes(k), fresh, n)
        end do
        if (allocated(fonts)) deallocate (fonts)
        allocate (fonts(n))
        fonts = fresh(1:n)
        call write_cache(fonts, folders)
        loaded = .true.
    contains
        subroutine push(e)
            type(font_entry_t), intent(in) :: e
            type(font_entry_t), allocatable :: grown(:)
            if (n == size(fresh)) then
                allocate (grown(2 * n))
                grown(1:n) = fresh(1:n)
                call move_alloc(grown, fresh)
            end if
            n = n + 1
            fresh(n) = e
        end subroutine push
    end subroutine font_index

    subroutine font_index_rebuild()
        !! Forget the index and the cache, then scan again.
        character(len=:), allocatable :: cache
        integer :: u, ios
        cache = cache_path()
        open (newunit=u, file=cache, status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
        loaded = .false.
        n_answers = 0
        call font_index()
    end subroutine font_index_rebuild

    subroutine font_index_refresh()
        !! For a program that runs while fonts are installed or removed.
        loaded = .false.
        n_answers = 0
        call font_index()
    end subroutine font_index_refresh

    ! --- folders ------------------------------------------------------------

    function settings_key() result(key)
        !! All that decides which folders are looked through.
        character(len=:), allocatable :: key
        key = env("FORTFONT_PATH") // "|" // env("HOME") // "|" // env("USERPROFILE") // "|" // &
            env("XDG_DATA_HOME") // "|" // env("WINDIR") // "|" // env("LOCALAPPDATA") // "|" // &
            env("ProgramFiles") // "|" // env("ProgramFiles(x86)")
    end function settings_key

    integer(int64) function folder_time(path) result(time)
        !! 0: the system does not say.
        character(*), intent(in) :: path
        type(file_info_t) :: info
        type(status_t) :: status
        call file_info(path, info, status)
        time = ABSENT
        if (status%ok()) time = max(0_int64, info%modified)
    end function folder_time

    logical function is_current(known)
        type(folders_t), intent(in) :: known
        integer :: k
        is_current = .false.
        if (known%n == 0) return
        if (known%key /= settings_key()) return
        do k = 1, known%n
            if (known%time(k) == 0) return
            if (folder_time(trim(known%path(k))) /= known%time(k)) return
        end do
        is_current = .true.
    end function is_current

    subroutine note_folder(folders, path, time)
        type(folders_t), intent(inout) :: folders
        character(*), intent(in) :: path
        integer(int64), intent(in) :: time
        character(len=1024), allocatable :: paths(:)
        integer(int64), allocatable :: times(:)
        if (.not. allocated(folders%path)) allocate (folders%path(64), folders%time(64))
        if (folders%n == size(folders%path)) then
            allocate (paths(2 * folders%n), times(2 * folders%n))
            paths(:folders%n) = folders%path
            times(:folders%n) = folders%time
            call move_alloc(paths, folders%path)
            call move_alloc(times, folders%time)
        end if
        folders%n = folders%n + 1
        folders%path(folders%n) = path
        folders%time(folders%n) = merge(time, 0_int64, len(path) <= 1024)
    end subroutine note_folder

    subroutine list_font_files(files, sizes, folders)
        character(len=:), allocatable, intent(out) :: files(:)
        integer, allocatable, intent(out) :: sizes(:)
        type(folders_t), intent(out) :: folders
        character(len=1024), allocatable :: found(:)
        integer :: n, m, k
        character(len=:), allocatable :: home, data, paths
        allocate (found(256))
        n = 0
        folders%key = settings_key()
        ! FORTFONT_PATH (folders separated by ':') replaces the default folders.
        paths = env("FORTFONT_PATH")
        if (len(paths) > 0) then
            do while (len(paths) > 0)
                k = index(paths, merge(";", ":", system_name() == "windows"))
                if (k == 0) k = len(paths) + 1
                if (k > 1) call walk(paths(:k - 1), 0)
                paths = paths(min(k + 1, len(paths) + 1):)
            end do
            call collect()
            return
        end if
        home = env("HOME")
        if (len(home) == 0) home = env("USERPROFILE")
        data = env("XDG_DATA_HOME")
        if (len(data) == 0 .and. len(home) > 0) data = home // "/.local/share"
        if (len(data) > 0) call walk(data // "/fonts", 0)
        if (len(home) > 0) call walk(home // "/.fonts", 0)
        if (system_name() == "windows") then
            data = env("WINDIR")
            if (len(data) == 0) data = "C:/Windows"
            call walk(data // "/Fonts", 0)
            data = env("LOCALAPPDATA")
            if (len(data) > 0) call walk(data // "/Microsoft/Windows/Fonts", 0)
            ! Office's cloud fonts, which Word downloads when a document uses
            ! them (Aptos, Gill Sans MT, Parchment, ...), a folder per family
            if (len(data) > 0) call walk(data // "/Microsoft/FontCache/4/CloudFonts", 0)
            ! the fonts Microsoft Office brings for its own use
            data = env("ProgramFiles")
            if (len(data) == 0) data = "C:/Program Files"
            call walk(data // "/Microsoft Office/root/vfs/Fonts/private", 0)
            data = env("ProgramFiles(x86)")
            if (len(data) > 0) call walk(data // "/Microsoft Office/root/vfs/Fonts/private", 0)
        end if
        if (system_name() == "fortos") call walk("/opt/fortos/fonts", 0)
        call walk("/usr/share/fonts", 0)
        call walk("/usr/local/share/fonts", 0)
        if (system_name() == "macos") then
            if (len(home) > 0) call walk(home // "/Library/Fonts", 0)
            call walk("/Library/Fonts", 0)
            call walk("/System/Library/Fonts", 0)
            ! the fonts Microsoft Office brings inside each of its applications
            call walk("/Applications/Microsoft Word.app/Contents/Resources/DFonts", 0)
            call walk("/Applications/Microsoft PowerPoint.app/Contents/Resources/DFonts", 0)
            call walk("/Applications/Microsoft Excel.app/Contents/Resources/DFonts", 0)
        end if
        call collect()
    contains
        subroutine collect()
            type(file_info_t) :: info
            type(status_t) :: status
            m = 1
            do k = 1, n
                m = max(m, len_trim(found(k)))
            end do
            allocate (character(len=m) :: files(n))
            allocate (sizes(n))
            do k = 1, n
                files(k) = trim(found(k))
                call file_info(trim(found(k)), info, status)
                sizes(k) = -1
                if (status%ok()) sizes(k) = int(min(info%size, int(huge(1), int64)))
            end do
        end subroutine collect

        recursive subroutine walk(dir, depth)
            character(*), intent(in) :: dir
            integer, intent(in) :: depth
            type(string_list_t) :: names
            integer, allocatable :: kinds(:)
            type(status_t) :: status
            character(len=:), allocatable :: full
            integer :: k
            if (depth > 8) return
            call note_folder(folders, dir, folder_time(dir)) ! before looking, so that no change is missed
            call folder_list(dir, names, kinds, status)
            if (.not. status%ok()) return
            do k = 1, names%n
                full = dir // "/" // names%items(k)%s
                ! Font files by name; a link may lead to a folder and is
                ! listed as one, which fails harmlessly on files.
                if (is_font_name(names%items(k)%s) .and. kinds(k) /= KIND_FOLDER) then
                    call add(full)
                else if (kinds(k) == KIND_FOLDER .or. kinds(k) == KIND_LINK) then
                    call walk(full, depth + 1)
                end if
            end do
        end subroutine walk

        subroutine add(path)
            character(*), intent(in) :: path
            character(len=1024), allocatable :: grown(:)
            if (n == size(found)) then
                allocate (grown(2 * n))
                grown(1:n) = found(1:n)
                call move_alloc(grown, found)
            end if
            n = n + 1
            found(n) = path
        end subroutine add
    end subroutine list_font_files

    logical function is_font_name(name)
        character(*), intent(in) :: name
        character(len=:), allocatable :: l
        integer :: n
        l = lower(name)
        n = len(l)
        is_font_name = .false.
        if (n < 5) return
        is_font_name = any(l(n - 3:n) == [".ttf", ".otf", ".otb", ".ttc", ".otc"])
    end function is_font_name

    ! --- headers -------------------------------------------------------------

    subroutine read_font_headers(path, file_size, out, n)
        !! Every face of a font file appended to out(1:n), reading only headers.
        character(*), intent(in) :: path
        integer, intent(in) :: file_size
        type(font_entry_t), allocatable, intent(inout) :: out(:)
        integer, intent(inout) :: n
        integer :: nfaces, k, start
        integer(int8) :: head(12)
        type(file_t) :: file
        type(status_t) :: status
        call file_open(file, path, OPEN_READ, status)
        if (.not. status%ok()) return
        if (.not. read_bytes(file, 1, head)) then
            nfaces = 0
        else if (all(head(1:4) == int([116, 116, 99, 102], int8))) then
            nfaces = be32(head, 9)
            do k = 0, min(nfaces, 64) - 1
                start = read32(file, 13 + 4 * k)
                call read_face(start, k)
            end do
        else
            call read_face(0, 0)
        end if
        call file_close(file, status)
    contains
        subroutine read_face(start, face)
            integer, intent(in) :: start, face
            type(font_entry_t) :: e
            integer :: ntables, t, tag_off, offset, length, name_off, name_len, os2_off, os2_len
            integer :: loc_off, eblc_off, cblc_off, glyf_off
            integer(int8), allocatable :: dir(:), blob(:)
            character(4) :: tag
            ntables = read16(file, start + 5)
            if (ntables <= 0 .or. ntables > 200) return
            allocate (dir(16 * ntables))
            if (.not. read_bytes(file, start + 13, dir)) return
            name_off = 0
            name_len = 0
            os2_off = 0
            os2_len = 0
            eblc_off = 0
            cblc_off = 0
            glyf_off = 0
            do t = 0, ntables - 1
                tag_off = 16 * t
                tag = transfer(dir(tag_off + 1:tag_off + 4), tag)
                offset = be32(dir, tag_off + 9)
                length = be32(dir, tag_off + 13)
                select case (tag)
                case ("name")
                    name_off = offset
                    name_len = length
                case ("OS/2")
                    os2_off = offset
                    os2_len = length
                case ("EBLC")
                    eblc_off = offset
                case ("CBLC")
                    cblc_off = offset
                case ("glyf", "CFF ", "CFF2")
                    ! bitmap fonts such as chicago95's .otb carry an empty glyf
                    if (length > 0) glyf_off = offset
                end select
            end do
            if (name_off == 0 .or. name_len <= 0 .or. name_off + name_len > file_size) return
            allocate (blob(name_len))
            if (.not. read_bytes(file, name_off + 1, blob)) return
            e%legacy = name_record(blob, 1)
            e%family = name_record(blob, 16)
            if (len(e%family) == 0) e%family = e%legacy
            e%style = name_record(blob, 17)
            if (len(e%style) == 0) e%style = name_record(blob, 2)
            if (len(e%family) == 0) return
            if (os2_off > 0 .and. os2_len >= 64) then
                e%weight = read16(file, os2_off + 5)
                e%italic = iand(read16(file, os2_off + 63), 1) /= 0
            else
                call style_wanted(e%style, e%weight, e%italic)
            end if
            allocate (e%ppems(0))
            loc_off = max(eblc_off, cblc_off)
            if (loc_off > 0) e%ppems = strike_sizes(file, loc_off)
            ! scalable: outlines, or colour bitmaps, which are drawn scaled
            e%outlines = glyf_off > 0 .or. cblc_off > 0
            e%path = path
            e%face = face
            e%size = file_size
            if (n == size(out)) out = [out, out]
            n = n + 1
            out(n) = e
        end subroutine read_face
    end subroutine read_font_headers

    function strike_sizes(file, at) result(ppems)
        type(file_t), intent(in) :: file
        integer, intent(in) :: at
        integer, allocatable :: ppems(:)
        integer :: n, k
        integer(int8) :: b(1)
        n = read32(file, at + 5)
        allocate (ppems(max(0, min(n, 64))))
        do k = 1, size(ppems)
            if (.not. read_bytes(file, at + 8 + 48 * (k - 1) + 45 + 1, b)) b = 0
            ppems(k) = iand(int(b(1)), 255)
        end do
    end function strike_sizes

    function name_record(blob, id) result(s)
        !! A name of the name table (Windows English or Unicode, else Mac Roman).
        integer(int8), intent(in) :: blob(:)
        integer, intent(in) :: id
        character(len=:), allocatable :: s
        integer :: n, k, rec, platform, encoding, language, strings, best, rank, best_rank
        integer :: length, offset, j, c
        s = ""
        if (size(blob) < 6) return
        n = be16(blob, 3)
        strings = be16(blob, 5)
        best = -1
        best_rank = 99
        do k = 0, n - 1
            rec = 7 + 12 * k
            if (rec + 11 > size(blob)) exit
            if (be16(blob, rec + 6) /= id) cycle
            platform = be16(blob, rec)
            encoding = be16(blob, rec + 2)
            language = be16(blob, rec + 4)
            rank = 99
            if (platform == 3 .and. (encoding == 1 .or. encoding == 10)) then
                rank = merge(0, 1, language == 1033)
            else if (platform == 0) then
                rank = 2
            else if (platform == 1 .and. encoding == 0) then
                rank = 3
            end if
            if (rank < best_rank) then
                best_rank = rank
                best = rec
            end if
        end do
        if (best < 0) return
        platform = be16(blob, best)
        length = be16(blob, best + 8)
        offset = strings + be16(blob, best + 10)
        if (offset + length > size(blob)) return
        if (platform == 1) then
            s = repeat(" ", length)
            do j = 1, length
                s(j:j) = achar(iand(int(blob(offset + j)), 255))
            end do
        else
            s = repeat(" ", length / 2)
            do j = 1, length / 2
                c = be16(blob, offset + 2 * j - 1)
                if (c < 128) then
                    s(j:j) = achar(c)
                else
                    s(j:j) = "?"
                end if
            end do
        end if
    end function name_record

    ! --- cache ----------------------------------------------------------------

    function cache_path() result(p)
        character(len=:), allocatable :: p, base
        base = env("XDG_CACHE_HOME")
        if (len(base) == 0) base = env("HOME") // "/.cache"
        p = base // "/fortfont-index.txt"
    end function cache_path

    subroutine read_cache(entries, folders)
        type(font_entry_t), allocatable, intent(out) :: entries(:)
        type(folders_t), intent(out) :: folders
        type(font_entry_t) :: e
        type(font_entry_t), allocatable :: read(:), more(:)
        type(status_t) :: status
        character(len=:), allocatable :: text, rest, field
        integer :: count, at, ending, k, n
        logical :: ok
        allocate (entries(0), read(256))
        count = 0
        at = 1
        call file_read_all(cache_path(), text, status)
        if (.not. status%ok()) return
        if (next_line() /= CACHE_VERSION) return
        folders%key = next_line()
        do while (at <= len(text))
            ending = index(text(at:), achar(9))
            if (ending == 0) exit
            if (text(at:at + ending - 2) /= "folder") exit
            ! folder TAB path TAB time
            rest = next_line()
            field = next_field(rest)
            field = next_field(rest)
            call note_folder(folders, field, number(rest, ok))
            if (.not. ok) folders%time(folders%n) = 0
        end do
        do while (at <= len(text))
            ! path TAB face TAB size TAB weight TAB italic TAB outlines TAB family TAB style
            ! TAB legacy TAB ppems
            rest = next_line()
            ok = has_all_fields(rest)
            if (ok) call read_entry()
            if (.not. ok) then
                folders%n = 0 ! cut off: the font is read again
                cycle
            end if
            if (count == size(read)) then
                allocate (more(2 * count))
                more(:count) = read
                call move_alloc(more, read)
            end if
            count = count + 1
            read(count) = e
        end do
        entries = read(1:count)
    contains
        function next_line() result(line)
            character(len=:), allocatable :: line
            integer :: n
            n = index(text(at:), new_line("a")) - 1
            if (n < 0) n = len(text) - at + 1
            line = text(at:at + n - 1)
            at = at + n + 1
        end function next_line

        subroutine read_entry()
            integer(int64) :: f(5)
            logical :: is_number(5)
            e%path = next_field(rest)
            do k = 1, 5
                f(k) = number(next_field(rest), is_number(k))
            end do
            ok = all(is_number)
            e%face = int(f(1))
            e%size = int(f(2))
            e%weight = int(f(3))
            e%italic = f(4) /= 0
            e%outlines = f(5) /= 0
            e%family = next_field(rest)
            e%style = next_field(rest)
            e%legacy = next_field(rest)
            n = count_commas(rest)
            if (allocated(e%ppems)) deallocate (e%ppems)
            allocate (e%ppems(n))
            do k = 1, n
                e%ppems(k) = int(number(next_field(rest, ","), is_number(1)))
            end do
        end subroutine read_entry
    end subroutine read_cache

    integer(int64) function number(text, ok)
        character(*), intent(in) :: text
        logical, intent(out) :: ok
        integer :: k, first
        number = 0
        first = 1
        if (len(text) > 1) first = merge(2, 1, text(1:1) == "-")
        ok = len(text) >= first .and. len(text) < 20
        do k = first, len(text)
            if (.not. ok) return
            ok = text(k:k) >= "0" .and. text(k:k) <= "9"
            if (ok) number = 10 * number + ichar(text(k:k)) - ichar("0")
        end do
        if (first == 2) number = -number
    end function number

    subroutine write_cache(entries, folders)
        type(font_entry_t), intent(in) :: entries(:)
        type(folders_t), intent(in) :: folders
        integer :: k, j
        character(len=:), allocatable :: path, line, dir, text
        type(status_t) :: status
        character(len=20) :: num
        path = cache_path()
        dir = path(:index(path, "/", back=.true.) - 1)
        call folder_create(dir, status, permissions=int(o"755"), parents=.true.)
        if (.not. status%ok()) return
        text = CACHE_VERSION // new_line("a") // folders%key // new_line("a")
        do k = 1, folders%n
            write (num, '(i0)') folders%time(k)
            text = text // "folder" // achar(9) // trim(folders%path(k)) // achar(9) // trim(num) // new_line("a")
        end do
        do k = 1, size(entries)
            associate (e => entries(k))
                line = e%path // achar(9) // itoa(e%face) // achar(9) // itoa(e%size) // &
                    achar(9) // itoa(e%weight) // achar(9) // itoa(merge(1, 0, e%italic)) // &
                    achar(9) // itoa(merge(1, 0, e%outlines)) // achar(9) // e%family // &
                    achar(9) // e%style // achar(9) // e%legacy // achar(9)
                do j = 1, size(e%ppems)
                    write (num, '(i0)') e%ppems(j)
                    line = line // trim(num) // ","
                end do
            end associate
            text = text // line // new_line("a")
        end do
        ! In one step, as other programs may read or write it now.
        call file_write_all(path, text, status)
    end subroutine write_cache

    pure logical function has_all_fields(line)
        character(*), intent(in) :: line
        integer :: k
        has_all_fields = count([(line(k:k) == achar(9), k=1, len(line))]) == 9
    end function has_all_fields

    function next_field(rest, sep) result(field)
        character(len=:), allocatable, intent(inout) :: rest
        character, intent(in), optional :: sep
        character(len=:), allocatable :: field
        character :: s
        integer :: k
        s = achar(9)
        if (present(sep)) s = sep
        k = index(rest, s)
        if (k == 0) then
            field = rest
            rest = ""
        else
            field = rest(:k - 1)
            rest = rest(k + 1:)
        end if
    end function next_field

    pure integer function count_commas(s)
        character(*), intent(in) :: s
        integer :: k
        count_commas = 0
        do k = 1, len(s)
            if (s(k:k) == ",") count_commas = count_commas + 1
        end do
    end function count_commas

    ! --- helpers ----------------------------------------------------------------

    integer function read16(file, pos)
        type(file_t), intent(in) :: file
        integer, intent(in) :: pos
        integer(int8) :: b(2)
        read16 = 0
        if (read_bytes(file, pos, b)) read16 = be16(b, 1)
    end function read16

    integer function read32(file, pos)
        type(file_t), intent(in) :: file
        integer, intent(in) :: pos
        integer(int8) :: b(4)
        read32 = 0
        if (read_bytes(file, pos, b)) read32 = be32(b, 1)
    end function read32

    pure integer function hash(s)
        !! FNV-1a of a string, non-negative.
        character(*), intent(in) :: s
        integer(int64) :: h
        integer :: k
        h = 2166136261_int64
        do k = 1, len(s)
            h = iand(ieor(h, int(iachar(s(k:k)), int64)) * 16777619_int64, 2147483647_int64)
        end do
        hash = int(h)
    end function hash

    pure integer function be16(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        be16 = 256 * iand(int(b(at)), 255) + iand(int(b(at + 1)), 255)
    end function be16

    pure integer function be32(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        be32 = ior(ishft(be16(b, at), 16), be16(b, at + 2))
    end function be32

    function env(name) result(v)
        character(*), intent(in) :: name
        character(len=:), allocatable :: v
        integer :: n, st
        call get_environment_variable(name, length=n, status=st)
        v = ""
        if (st /= 0 .or. n == 0) return
        v = repeat(" ", n)
        call get_environment_variable(name, v)
    end function env

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') i
        s = trim(b)
    end function itoa

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function lower

end module fortfont_find
