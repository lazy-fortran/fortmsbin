module msb_xls
    !! Excel 97-2003 workbooks ([MS-XLS], BIFF8) as Excel workbooks (.xlsx):
    !! the sheets with their names, the cells' numbers, texts, booleans and
    !! errors, formulas as Excel writes them (shared ones included) with
    !! their last results, and the columns' widths.
    use iso_fortran_env, only: int8, int64, real64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, builder_t, str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use msb_cfb, only: cfb_t, cfb_open, cfb_stream, le16, le32, lei32
    use msb_text, only: cp1252, xml_text, itoa, real_text
    implicit none
    private

    public :: xls_to_xlsx

    type :: sheet_t
        character(len=:), allocatable :: name
        integer :: at = 0
    end type sheet_t

    type :: shared_t
        integer :: row = 0, col = 0
        integer(int8), allocatable :: rgce(:)
    end type shared_t

    type :: text_t
        character(len=:), allocatable :: s
    end type text_t

    ! the functions of fixed argument count by their index (ptgFunc): name
    ! and count; ptgFuncVar names come from the same table
    type :: fn_t
        integer :: id
        character(len=12) :: name
        integer :: argc
    end type fn_t
    type(fn_t), parameter :: FNS(*) = [fn_t(0, "COUNT", -1), fn_t(1, "IF", -1), fn_t(2, "ISNA", 1), &
        fn_t(3, "ISERROR", 1), fn_t(4, "SUM", -1), fn_t(5, "AVERAGE", -1), fn_t(6, "MIN", -1), &
        fn_t(7, "MAX", -1), fn_t(8, "ROW", -1), fn_t(9, "COLUMN", -1), fn_t(10, "NA", 0), &
        fn_t(11, "NPV", -1), fn_t(12, "STDEV", -1), fn_t(13, "DOLLAR", -1), fn_t(14, "FIXED", -1), &
        fn_t(15, "SIN", 1), fn_t(16, "COS", 1), fn_t(17, "TAN", 1), fn_t(18, "ATAN", 1), fn_t(19, "PI", 0), &
        fn_t(20, "SQRT", 1), fn_t(21, "EXP", 1), fn_t(22, "LN", 1), fn_t(23, "LOG10", 1), fn_t(24, "ABS", 1), &
        fn_t(25, "INT", 1), fn_t(26, "SIGN", 1), fn_t(27, "ROUND", 2), fn_t(28, "LOOKUP", -1), &
        fn_t(29, "INDEX", -1), fn_t(30, "REPT", 2), fn_t(31, "MID", 3), fn_t(32, "LEN", 1), &
        fn_t(33, "VALUE", 1), fn_t(34, "TRUE", 0), fn_t(35, "FALSE", 0), fn_t(36, "AND", -1), &
        fn_t(37, "OR", -1), fn_t(38, "NOT", 1), fn_t(39, "MOD", 2), fn_t(46, "VAR", -1), fn_t(48, "TEXT", 2), &
        fn_t(63, "RAND", 0), fn_t(64, "MATCH", -1), fn_t(65, "DATE", 3), fn_t(66, "TIME", 3), &
        fn_t(67, "DAY", 1), fn_t(68, "MONTH", 1), fn_t(69, "YEAR", 1), fn_t(70, "WEEKDAY", -1), &
        fn_t(71, "HOUR", 1), fn_t(72, "MINUTE", 1), fn_t(73, "SECOND", 1), fn_t(74, "NOW", 0), &
        fn_t(77, "ROWS", 1), fn_t(78, "COLUMNS", 1), fn_t(97, "ATAN2", 2), fn_t(98, "ASIN", 1), &
        fn_t(99, "ACOS", 1), fn_t(100, "CHOOSE", -1), fn_t(101, "HLOOKUP", -1), fn_t(102, "VLOOKUP", -1), &
        fn_t(109, "LOG", -1), fn_t(111, "CHAR", 1), fn_t(112, "LOWER", 1), fn_t(113, "UPPER", 1), &
        fn_t(114, "PROPER", 1), fn_t(115, "LEFT", -1), fn_t(116, "RIGHT", -1), fn_t(117, "EXACT", 2), &
        fn_t(118, "TRIM", 1), fn_t(119, "REPLACE", 4), fn_t(120, "SUBSTITUTE", -1), fn_t(121, "CODE", 1), &
        fn_t(124, "FIND", -1), fn_t(127, "ISTEXT", 1), fn_t(128, "ISNUMBER", 1), fn_t(129, "ISBLANK", 1), &
        fn_t(140, "DATEVALUE", 1), fn_t(162, "CLEAN", 1), fn_t(165, "PRODUCT", -1), fn_t(169, "COUNTA", -1), &
        fn_t(184, "FACT", 1), fn_t(197, "TRUNC", -1), fn_t(212, "ROUNDUP", 2), fn_t(213, "ROUNDDOWN", 2), &
        fn_t(220, "DAYS360", -1), fn_t(221, "TODAY", 0), fn_t(227, "MEDIAN", -1), fn_t(228, "SUMPRODUCT", -1), &
        fn_t(285, "FLOOR", 2), fn_t(288, "CEILING", 2), fn_t(336, "CONCATENATE", -1), fn_t(337, "POWER", 2), &
        fn_t(342, "RADIANS", 1), fn_t(343, "DEGREES", 1), fn_t(344, "SUBTOTAL", -1), fn_t(345, "SUMIF", -1), &
        fn_t(346, "COUNTIF", 2), fn_t(347, "COUNTBLANK", 1), fn_t(361, "AVERAGEA", -1), &
        fn_t(362, "MAXA", -1), fn_t(363, "MINA", -1)]

contains

    subroutine xls_to_xlsx(bytes, out, st)
        !! The Excel 97-2003 file `bytes` as the bytes of an Excel workbook.
        integer(int8), intent(in) :: bytes(:)
        integer(int8), allocatable, intent(out) :: out(:)
        type(status_t), intent(out) :: st
        type(cfb_t) :: f
        integer(int8), allocatable :: wb(:)
        type(sheet_t), allocatable :: sheets(:)
        type(text_t), allocatable :: sst(:)
        integer, allocatable :: xti(:)
        type(zip_writer_t) :: z
        type(builder_t) :: wbx, rels, types
        integer :: k
        call cfb_open(bytes, f, st)
        if (.not. st%ok()) return
        call cfb_stream(f, "Workbook", wb, st)
        if (.not. st%ok()) call cfb_stream(f, "Book", wb, st)
        if (.not. st%ok()) return
        if (le16(wb, 0) /= 2057 .or. le16(wb, 4) /= 1536) then
            st = status_fail(STD_ERR_FORMAT, "not an Excel 97-2003 (BIFF8) workbook")
            return
        end if
        call globals(wb, sheets, sst, xti)
        call types%add('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Types xmlns="http://' // &
            'schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType=' // &
            '"application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType=' // &
            '"application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>')
        call wbx%add('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><workbook xmlns="http://schemas.' // &
            'openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/' // &
            'officeDocument/2006/relationships"><sheets>')
        call rels%add('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://' // &
            'schemas.openxmlformats.org/package/2006/relationships">')
        do k = 1, size(sheets)
            call types%add('<Override PartName="/xl/worksheets/sheet' // itoa(k) // '.xml" ContentType="' // &
                'application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>')
            call wbx%add('<sheet name="' // sheets(k)%name // '" sheetId="' // itoa(k) // '" r:id="rId' // &
                itoa(k) // '"/>')
            call rels%add('<Relationship Id="rId' // itoa(k) // '" Type="http://schemas.openxmlformats.org/' // &
                'officeDocument/2006/relationships/worksheet" Target="worksheets/sheet' // itoa(k) // '.xml"/>')
            call zip_add(z, "xl/worksheets/sheet" // itoa(k) // ".xml", str_to_bytes(sheet_xml(wb, sheets(k)%at, &
                sst, sheets, xti)))
        end do
        call types%add('</Types>')
        call wbx%add('</sheets></workbook>')
        call rels%add('</Relationships>')
        call zip_add(z, "[Content_Types].xml", str_to_bytes(types%str()))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship ' // &
            'Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes(wbx%str()))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes(rels%str()))
        call zip_finish(z, out)
    end subroutine xls_to_xlsx

    subroutine globals(wb, sheets, sst, xti)
        !! The workbook globals: the sheets, the shared strings and the
        !! sheets the external sheet references name (xti: first sheet).
        integer(int8), intent(in) :: wb(:)
        type(sheet_t), allocatable, intent(out) :: sheets(:)
        type(text_t), allocatable, intent(out) :: sst(:)
        integer, allocatable, intent(out) :: xti(:)
        integer :: at, id, ln, n, k, used
        integer(int8), allocatable :: data(:)
        type(sheet_t) :: s
        integer, allocatable :: breaks(:)
        allocate (sheets(0), sst(0), xti(0))
        at = 0
        do while (at + 4 <= size(wb))
            id = le16(wb, at)
            ln = le16(wb, at + 2)
            select case (id)
            case (int(z'0085'))
                s%at = lei32(wb, at + 4)
                s%name = short_string(wb, at + 4 + 6, used)
                ! worksheets only (dt 0), not charts or macro sheets
                if (iand(int(wb(at + 4 + 6)), 255) == 0) sheets = [sheets, s]
            case (int(z'00FC'))
                ! the shared strings, continued in CONTINUE records
                call joined_record(wb, at, data, breaks)
                n = int(le32(data, 4))
                deallocate (sst)
                allocate (sst(n))
                used = 8
                do k = 1, n
                    if (used >= size(data)) then
                        sst(k)%s = ""
                        cycle
                    end if
                    sst(k)%s = rich_string(data, used, breaks)
                end do
            case (int(z'0017'))
                n = le16(wb, at + 4)
                deallocate (xti)
                allocate (xti(n))
                do k = 0, n - 1
                    xti(k + 1) = le16(wb, at + 4 + 2 + 6 * k + 2)
                end do
            case (int(z'000A'))
                exit
            end select
            at = at + 4 + ln
        end do
    end subroutine globals

    subroutine joined_record(wb, at, data, breaks)
        !! The data of the record at `at` and of the CONTINUE records after
        !! it, joined, with the offsets where each continuation begins.
        integer(int8), intent(in) :: wb(:)
        integer, intent(in) :: at
        integer(int8), allocatable, intent(out) :: data(:)
        integer, allocatable, intent(out) :: breaks(:)
        integer :: p, ln
        ln = le16(wb, at + 2)
        data = wb(at + 5:at + 4 + ln)
        allocate (breaks(0))
        p = at + 4 + ln
        do while (p + 4 <= size(wb))
            if (le16(wb, p) /= int(z'003C')) exit
            ln = le16(wb, p + 2)
            breaks = [breaks, size(data)]
            data = [data, wb(p + 5:p + 4 + ln)]
            p = p + 4 + ln
        end do
    end subroutine joined_record

    function rich_string(d, at, breaks) result(s)
        !! The XLUnicodeRichExtendedString at `at` (advanced past it), whose
        !! characters may go on in a continuation with a new flags byte.
        integer(int8), intent(in) :: d(:)
        integer, intent(inout) :: at
        integer, intent(in) :: breaks(:)
        character(len=:), allocatable :: s
        integer :: cch, flags, runs, ext, k, p
        logical :: high
        type(builder_t) :: b
        cch = le16(d, at)
        flags = iand(int(d(at + 3)), 255)
        high = btest(flags, 0)
        p = at + 3
        runs = 0
        ext = 0
        if (btest(flags, 3)) then
            runs = le16(d, p)
            p = p + 2
        end if
        if (btest(flags, 2)) then
            ext = int(le32(d, p))
            p = p + 4
        end if
        k = 0
        do while (k < cch .and. p < size(d))
            if (any(breaks == p) .and. k > 0) then
                ! a continuation: its own flags byte says how wide its characters are
                high = btest(iand(int(d(p + 1)), 255), 0)
                p = p + 1
            end if
            if (high) then
                call b%add(xml_text(le16(d, p)))
                p = p + 2
            else
                call b%add(xml_text(cp1252(int(d(p + 1)))))
                p = p + 1
            end if
            k = k + 1
        end do
        at = p + 4 * runs + ext
        s = b%str()
    end function rich_string

    function short_string(d, at, used) result(s)
        !! A ShortXLUnicodeString (1-byte count) at `at`.
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: at
        integer, intent(out) :: used
        character(len=:), allocatable :: s
        integer :: cch, k
        logical :: high
        cch = iand(int(d(at + 1)), 255)
        high = btest(iand(int(d(at + 2)), 255), 0)
        s = ""
        do k = 0, cch - 1
            if (high) then
                s = s // xml_text(le16(d, at + 2 + 2 * k))
            else
                s = s // xml_text(cp1252(int(d(at + 3 + k))))
            end if
        end do
        used = 2 + cch * merge(2, 1, high)
    end function short_string

    function long_string(d, at) result(s)
        !! An XLUnicodeString (2-byte count) at `at`.
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: at
        character(len=:), allocatable :: s
        integer :: cch, k
        logical :: high
        cch = le16(d, at)
        high = btest(iand(int(d(at + 3)), 255), 0)
        s = ""
        do k = 0, cch - 1
            if (high) then
                s = s // xml_text(le16(d, at + 3 + 2 * k))
            else
                s = s // xml_text(cp1252(int(d(at + 4 + k))))
            end if
        end do
    end function long_string

    real(real64) function rk_value(rk) result(v)
        integer(int64), intent(in) :: rk
        integer(int64) :: bits
        integer :: i
        if (btest(rk, 1)) then
            i = int(ishft(rk, -2))
            if (i >= 2**29) i = i - 2**30
            v = real(i, real64)
        else
            bits = ishft(iand(rk, int(z'FFFFFFFC', int64)), 32)
            v = transfer(bits, v)
        end if
        if (btest(rk, 0)) v = v / 100.0_real64
    end function rk_value

    function sheet_xml(wb, start, sst, sheets, xti) result(xml)
        !! The worksheet whose BOF is at `start` as SpreadsheetML.
        integer(int8), intent(in) :: wb(:)
        integer, intent(in) :: start
        type(text_t), intent(in) :: sst(:)
        type(sheet_t), intent(in) :: sheets(:)
        integer, intent(in) :: xti(:)
        character(len=:), allocatable :: xml
        type(builder_t) :: rows, cols
        type(shared_t), allocatable :: shared(:)
        integer :: at, id, ln, r, c, k, n, row_now, j
        real(real64) :: v
        character(len=:), allocatable :: formula, cell
        logical :: open_row
        allocate (shared(0))
        ! the shared formulas first: their cells may come before them
        at = start
        do while (at + 4 <= size(wb))
            id = le16(wb, at)
            ln = le16(wb, at + 2)
            if (id == int(z'04BC')) then
                block
                    type(shared_t) :: sh
                    integer :: cce
                    sh%row = le16(wb, at + 4)
                    sh%col = iand(int(wb(at + 4 + 5)), 255)
                    cce = le16(wb, at + 4 + 8)
                    sh%rgce = wb(at + 4 + 10 + 1:at + 4 + 10 + cce)
                    shared = [shared, sh]
                end block
            end if
            if (id == int(z'000A')) exit
            at = at + 4 + ln
        end do
        open_row = .false.
        row_now = -1
        at = start
        do while (at + 4 <= size(wb))
            id = le16(wb, at)
            ln = le16(wb, at + 2)
            r = le16(wb, at + 4)
            c = le16(wb, at + 6)
            cell = ""
            select case (id)
            case (int(z'00FD'))
                k = int(le32(wb, at + 4 + 6))
                if (k >= 0 .and. k < size(sst)) cell = '<c r="' // ref(r, c) // '" t="inlineStr"><is><t xml:space=' // &
                    '"preserve">' // sst(k + 1)%s // '</t></is></c>'
            case (int(z'0204'))
                cell = '<c r="' // ref(r, c) // '" t="inlineStr"><is><t xml:space="preserve">' // &
                    long_string(wb, at + 4 + 6) // '</t></is></c>'
            case (int(z'0203'))
                v = transfer(wb(at + 4 + 6 + 1:at + 4 + 6 + 8), v)
                cell = '<c r="' // ref(r, c) // '"><v>' // real_text(v) // '</v></c>'
            case (int(z'027E'))
                cell = '<c r="' // ref(r, c) // '"><v>' // real_text(rk_value(le32(wb, at + 4 + 6))) // '</v></c>'
            case (int(z'00BD'))
                n = (ln - 6) / 6
                do k = 0, n - 1
                    call put(r, c + k, '<c r="' // ref(r, c + k) // '"><v>' // &
                        real_text(rk_value(le32(wb, at + 4 + 4 + 6 * k + 2))) // '</v></c>')
                end do
            case (int(z'0205'))
                if (iand(int(wb(at + 4 + 8)), 255) == 0) then
                    cell = '<c r="' // ref(r, c) // '" t="b"><v>' // itoa(iand(int(wb(at + 4 + 6 + 1)), 255)) // &
                        '</v></c>'
                else
                    cell = '<c r="' // ref(r, c) // '" t="e"><v>' // error_text(iand(int(wb(at + 4 + 6 + 1)), 255)) // &
                        '</v></c>'
                end if
            case (int(z'0006'))
                formula = decompile(wb(at + 4 + 22 + 1:at + 4 + 22 + le16(wb, at + 4 + 20)), r, c, shared, sheets, xti)
                if (le16(wb, at + 4 + 12) == 65535) then
                    select case (iand(int(wb(at + 4 + 7)), 255))
                    case (0)
                        ! a text result, in the STRING record that follows
                        j = at + 4 + ln
                        do while (j + 4 <= size(wb))
                            if (le16(wb, j) == int(z'0207')) exit
                            if (le16(wb, j) == int(z'0006') .or. le16(wb, j) == int(z'000A')) then
                                j = -1
                                exit
                            end if
                            j = j + 4 + le16(wb, j + 2)
                        end do
                        cell = '<c r="' // ref(r, c) // '" t="str">' // fpart(formula) // '<v>'
                        if (j > 0) cell = cell // long_string(wb, j + 4)
                        cell = cell // '</v></c>'
                    case (1)
                        cell = '<c r="' // ref(r, c) // '" t="b">' // fpart(formula) // '<v>' // &
                            itoa(iand(int(wb(at + 4 + 9)), 255)) // '</v></c>'
                    case (2)
                        cell = '<c r="' // ref(r, c) // '" t="e">' // fpart(formula) // '<v>' // &
                            error_text(iand(int(wb(at + 4 + 9)), 255)) // '</v></c>'
                    case default
                        cell = '<c r="' // ref(r, c) // '" t="str">' // fpart(formula) // '<v></v></c>'
                    end select
                else
                    v = transfer(wb(at + 4 + 6 + 1:at + 4 + 6 + 8), v)
                    cell = '<c r="' // ref(r, c) // '">' // fpart(formula) // '<v>' // real_text(v) // '</v></c>'
                end if
            case (int(z'007D'))
                ! column widths in 1/256 of a character
                call cols%add('<col min="' // itoa(le16(wb, at + 4) + 1) // '" max="' // &
                    itoa(le16(wb, at + 6) + 1) // '" width="' // real_text(real(le16(wb, at + 8), real64) / &
                    256.0_real64) // '" customWidth="1"/>')
            case (int(z'000A'))
                exit
            end select
            if (len(cell) > 0) call put(r, c, cell)
            at = at + 4 + ln
        end do
        if (open_row) call rows%add('</row>')
        xml = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><worksheet xmlns="http://schemas.' // &
            'openxmlformats.org/spreadsheetml/2006/main">'
        if (len(cols%str()) > 0) xml = xml // '<cols>' // cols%str() // '</cols>'
        xml = xml // '<sheetData>' // rows%str() // '</sheetData></worksheet>'
    contains
        subroutine put(rr, cc, x)
            !! A cell, in a new row where its row begins (cells come in rows).
            integer, intent(in) :: rr, cc
            character(*), intent(in) :: x
            if (rr /= row_now) then
                if (open_row) call rows%add('</row>')
                call rows%add('<row r="' // itoa(rr + 1) // '">')
                open_row = .true.
                row_now = rr
            end if
            if (cc < 0) return
            call rows%add(x)
        end subroutine put
    end function sheet_xml

    function fpart(formula) result(s)
        character(*), intent(in) :: formula
        character(len=:), allocatable :: s
        s = ""
        if (len(formula) > 0) s = '<f>' // formula // '</f>'
    end function fpart

    function ref(r, c) result(s)
        !! Cell (r, c), from 0, as A1.
        integer, intent(in) :: r, c
        character(len=:), allocatable :: s
        s = column(c) // itoa(r + 1)
    end function ref

    function column(c) result(s)
        integer, intent(in) :: c
        character(len=:), allocatable :: s
        integer :: n
        s = ""
        n = c + 1
        do while (n > 0)
            s = achar(iachar("A") + mod(n - 1, 26)) // s
            n = (n - 1) / 26
        end do
    end function column

    function error_text(code) result(s)
        integer, intent(in) :: code
        character(len=:), allocatable :: s
        select case (code)
        case (0); s = "#NULL!"
        case (7); s = "#DIV/0!"
        case (15); s = "#VALUE!"
        case (23); s = "#REF!"
        case (29); s = "#NAME?"
        case (36); s = "#NUM!"
        case default; s = "#N/A"
        end select
    end function error_text

    recursive function decompile(rgce, row, col, shared, sheets, xti) result(f)
        !! A parsed formula as text ("" where it uses what is not read here);
        !! relative references of shared formulas from cell (row, col).
        integer(int8), intent(in) :: rgce(:)
        integer, intent(in) :: row, col
        type(shared_t), intent(in) :: shared(:)
        type(sheet_t), intent(in) :: sheets(:)
        integer, intent(in) :: xti(:)
        character(len=:), allocatable :: f
        type(text_t) :: stack(64)
        integer :: n, p, ptg, base, k, argc, id, grbit, cch
        character(len=:), allocatable :: a, b, args
        real(real64) :: v
        n = 0
        p = 0
        f = ""
        do while (p < size(rgce))
            ptg = iand(int(rgce(p + 1)), 255)
            base = ptg
            if (ptg >= 32) base = iand(ptg, 31) + 32
            p = p + 1
            select case (ptg)
            case (1)
                ! the cell's shared formula
                do k = 1, size(shared)
                    if (shared(k)%row == le16(rgce, p) .and. shared(k)%col == le16(rgce, p + 2)) then
                        f = decompile(shared(k)%rgce, row, col, shared, sheets, xti)
                        return
                    end if
                end do
                return
            case (3:14)
                if (n < 2) return
                b = stack(n)%s
                a = stack(n - 1)%s
                n = n - 1
                stack(n)%s = a // trim(OPS(ptg)) // b
            case (18)
                stack(n)%s = "+" // stack(n)%s
            case (19)
                stack(n)%s = "-" // stack(n)%s
            case (20)
                stack(n)%s = stack(n)%s // "%"
            case (21)
                stack(n)%s = "(" // stack(n)%s // ")"
            case (22)
                call push("")
            case (23)
                cch = iand(int(rgce(p + 1)), 255)
                a = ""
                if (btest(iand(int(rgce(p + 2)), 255), 0)) then
                    do k = 0, cch - 1
                        a = a // xml_text(le16(rgce, p + 2 + 2 * k))
                    end do
                    p = p + 2 + 2 * cch
                else
                    do k = 0, cch - 1
                        a = a // xml_text(cp1252(int(rgce(p + 3 + k))))
                    end do
                    p = p + 2 + cch
                end if
                call push("&quot;" // a // "&quot;")
            case (25)
                grbit = iand(int(rgce(p + 1)), 255)
                if (btest(grbit, 4) .and. n > 0) stack(n)%s = "SUM(" // stack(n)%s // ")"
                if (btest(grbit, 2)) then
                    p = p + 3 + 2 * (le16(rgce, p + 1) + 1)
                else
                    p = p + 3
                end if
            case (28)
                call push(error_text(iand(int(rgce(p + 1)), 255)))
                p = p + 1
            case (29)
                call push(trim(merge("TRUE ", "FALSE", rgce(p + 1) /= 0)))
                p = p + 1
            case (30)
                call push(itoa(le16(rgce, p)))
                p = p + 2
            case (31)
                v = transfer(rgce(p + 1:p + 8), v)
                call push(real_text(v))
                p = p + 8
            case default
                select case (base)
                case (int(z'21'))
                    id = le16(rgce, p)
                    p = p + 2
                    argc = -1
                    do k = 1, size(FNS)
                        if (FNS(k)%id == id) argc = FNS(k)%argc
                    end do
                    if (argc < 0) return
                    call call_fn(id, argc)
                case (int(z'22'))
                    argc = iand(int(rgce(p + 1)), 127)
                    id = iand(le16(rgce, p + 1), 32767)
                    p = p + 3
                    if (id == 255) return
                    call call_fn(id, argc)
                case (int(z'24'))
                    call push(cell_ref(le16(rgce, p), le16(rgce, p + 2), .false.))
                    p = p + 4
                case (int(z'2C'))
                    call push(cell_ref(le16(rgce, p), le16(rgce, p + 2), .true.))
                    p = p + 4
                case (int(z'25'))
                    call push(cell_ref(le16(rgce, p), le16(rgce, p + 4), .false.) // ":" // &
                        cell_ref(le16(rgce, p + 2), le16(rgce, p + 6), .false.))
                    p = p + 8
                case (int(z'2D'))
                    call push(cell_ref(le16(rgce, p), le16(rgce, p + 4), .true.) // ":" // &
                        cell_ref(le16(rgce, p + 2), le16(rgce, p + 6), .true.))
                    p = p + 8
                case (int(z'3A'))
                    call push(sheet_of(le16(rgce, p)) // cell_ref(le16(rgce, p + 2), le16(rgce, p + 4), .false.))
                    p = p + 6
                case (int(z'3B'))
                    call push(sheet_of(le16(rgce, p)) // cell_ref(le16(rgce, p + 2), le16(rgce, p + 6), .false.) // &
                        ":" // cell_ref(le16(rgce, p + 4), le16(rgce, p + 8), .false.))
                    p = p + 10
                case (int(z'2A'))
                    call push("#REF!")
                    p = p + 4
                case (int(z'2B'))
                    call push("#REF!")
                    p = p + 8
                case default
                    ! names, arrays and the rest: the result only
                    f = ""
                    return
                end select
            end select
        end do
        if (n == 1) f = stack(1)%s
    contains
        subroutine push(s)
            character(*), intent(in) :: s
            if (n >= size(stack)) return
            n = n + 1
            stack(n)%s = s
        end subroutine push

        subroutine call_fn(fid, cnt)
            integer, intent(in) :: fid, cnt
            integer :: q
            character(len=:), allocatable :: name
            name = ""
            do q = 1, size(FNS)
                if (FNS(q)%id == fid) name = trim(FNS(q)%name)
            end do
            if (len(name) == 0 .or. cnt > n) then
                n = 0
                return
            end if
            args = ""
            do q = n - cnt + 1, n
                args = args // stack(q)%s
                if (q < n) args = args // ","
            end do
            n = n - cnt
            call push(name // "(" // args // ")")
        end subroutine call_fn

        function cell_ref(rw, cw, relative_to_cell) result(s)
            !! A reference: $ where absolute; in shared formulas relative
            !! rows and columns are offsets from the cell.
            integer, intent(in) :: rw, cw
            logical, intent(in) :: relative_to_cell
            character(len=:), allocatable :: s
            integer :: rr, cc
            logical :: col_rel, row_rel
            row_rel = btest(cw, 15)
            col_rel = btest(cw, 14)
            rr = rw
            cc = iand(cw, 16383)
            if (relative_to_cell) then
                if (row_rel) then
                    rr = rw
                    if (rr >= 32768) rr = rr - 65536
                    rr = modulo(row + rr, 65536)
                end if
                if (col_rel) then
                    cc = iand(cw, 255)
                    if (cc >= 128) cc = cc - 256
                    cc = modulo(col + cc, 256)
                end if
            end if
            s = merge("  ", "$ ", col_rel)
            s = trim(s) // column(cc) // trim(merge("  ", "$ ", row_rel)) // itoa(rr + 1)
        end function cell_ref

        function sheet_of(ixti) result(s)
            integer, intent(in) :: ixti
            character(len=:), allocatable :: s
            s = ""
            if (ixti + 1 > size(xti)) return
            if (xti(ixti + 1) + 1 > size(sheets) .or. xti(ixti + 1) < 0) return
            s = sheets(xti(ixti + 1) + 1)%name
            if (scan(s, " -+()&'") > 0) s = "'" // s // "'"
            s = s // "!"
        end function sheet_of
    end function decompile

    pure function OPS(k) result(s)
        integer, intent(in) :: k
        character(len=8) :: s
        character(len=8), parameter :: T(3:14) = [character(len=8) :: "+", "-", "*", "/", "^", "&amp;", &
            "&lt;", "&lt;=", "=", "&gt;=", "&gt;", "&lt;&gt;"]
        s = T(k)
    end function OPS
end module msb_xls
