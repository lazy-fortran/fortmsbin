module msb_doc
    !! Word 97-2003 documents ([MS-DOC]) as Word documents (.docx): the main
    !! text from the piece table, character formatting from the CHPX pages
    !! (bold, italic, underline, strike, size, colour, font) and paragraph
    !! formatting from the PAPX pages (alignment, indents, spacing), both on
    !! top of the paragraph's style; headings and the title keep their style,
    !! tables become tables with their cell widths, fields show their results,
    !! and the page takes the last section's size and margins.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, builder_t, str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use msb_cfb, only: cfb_t, cfb_open, cfb_stream, le16, le32, lei32
    use msb_text, only: cp1252, xml_text, itoa
    use msb_art, only: find_blip
    implicit none
    private

    public :: doc_to_docx

    ! character properties: -1 not set
    type :: chp_t
        integer :: bold = -1, italic = -1, underline = -1, strike = -1, hps = -1, color = -1, font = -1
        logical :: vanish = .false.
        ! a picture: its place in the Data stream (sprmCPicLocation), special
        integer :: pic = -1
        logical :: special = .false.
    end type chp_t

    ! paragraph properties: -huge not set
    integer, parameter :: NONE = -huge(1)
    type :: pap_t
        integer :: istd = 0, jc = NONE, left = NONE, right = NONE, first = NONE
        integer :: before = NONE, after = NONE, line = NONE, line_rule = 0
        logical :: in_table = .false., ttp = .false.
        integer, allocatable :: edges(:)
        ! in a list: its list format override (1 on) and level
        integer :: ilfo = 0, ilvl = 0
        ! no space between paragraphs of the same style (sprmPFContextualSpacing)
        logical :: contextual = .false.
    end type pap_t

    ! a list: its id and each level's number format (Word's nfc: 0 decimal,
    ! 1 and 2 Roman, 3 and 4 letters, 23 bullet), start, text with
    ! placeholders and indents
    type :: list_t
        integer :: lsid = 0
        integer :: nfc(9) = 0, start(9) = 1, left(9) = -1, first(9) = 0
        character(len=32) :: text(9) = ""
    end type list_t

    type :: image_t
        character(len=:), allocatable :: ext
        integer(int8), allocatable :: bytes(:)
    end type image_t

    type :: style_t
        character(len=:), allocatable :: name
        integer :: base = 4095
        integer(int8), allocatable :: chpx(:), papx(:)
    end type style_t

    type :: run_t
        integer :: lo = 0, hi = 0       ! file offsets [lo, hi)
        integer(int8), allocatable :: grpprl(:)
        integer :: istd = 0             ! paragraphs: the style
    end type run_t

contains

    subroutine doc_to_docx(bytes, out, st)
        !! The Word 97-2003 file `bytes` as the bytes of a Word document.
        integer(int8), intent(in) :: bytes(:)
        integer(int8), allocatable, intent(out) :: out(:)
        type(status_t), intent(out) :: st
        type(cfb_t) :: f
        integer(int8), allocatable :: wd(:), tbl(:)
        integer :: flags, csw, pos, cslw, lw, blob, ccp, ncp, k
        integer, allocatable :: chars(:), fcs(:)
        type(run_t), allocatable :: chpx(:), papx(:)
        type(style_t), allocatable :: styles(:)
        character(len=64), allocatable :: fonts(:)
        character(len=:), allocatable :: body, sect
        ! the fields being read: their depth and whether in their code
        integer :: depth, ftc
        logical :: in_code(16)
        character(len=:), allocatable :: base_font
        ! the Data stream (pictures), the lists and the pictures written
        integer(int8), allocatable :: data(:)
        type(list_t), allocatable :: lists(:)
        integer, allocatable :: lfo_lsid(:)
        type(image_t), allocatable :: images(:)
        logical, allocatable :: lfo_used(:)
        type(status_t) :: st2
        call cfb_open(bytes, f, st)
        if (.not. st%ok()) return
        call cfb_stream(f, "WordDocument", wd, st)
        if (.not. st%ok()) return
        if (le16(wd, 0) /= 42476) then
            st = status_fail(STD_ERR_FORMAT, "not a Word 97-2003 document")
            return
        end if
        flags = le16(wd, 10)
        if (btest(flags, 8)) then
            st = status_fail(STD_ERR_FORMAT, "the document is encrypted")
            return
        end if
        if (btest(flags, 9)) then
            call cfb_stream(f, "1Table", tbl, st)
        else
            call cfb_stream(f, "0Table", tbl, st)
        end if
        if (.not. st%ok()) return
        csw = le16(wd, 32)
        pos = 34 + 2 * csw
        cslw = le16(wd, pos)
        lw = pos + 2
        ccp = lei32(wd, lw + 4 * 3)
        pos = lw + 4 * cslw
        blob = pos + 2
        call read_text(wd, tbl, fc(33), lcb(33), ccp, chars, fcs, ncp)
        call read_bins(wd, tbl, fc(12), lcb(12), .false., chpx)
        call read_bins(wd, tbl, fc(13), lcb(13), .true., papx)
        call read_styles(tbl, fc(1), lcb(1), styles, ftc)
        call read_fonts(tbl, fc(15), lcb(15), fonts)
        ! the text's default font: the style sheet's standard one
        base_font = "Times New Roman"
        if (ftc >= 0 .and. ftc < size(fonts)) then
            if (len_trim(fonts(ftc + 1)) > 0) base_font = trim(fonts(ftc + 1))
        end if
        sect = section(wd, tbl, fc(6), lcb(6))
        call cfb_stream(f, "Data", data, st2)
        call read_lists(tbl, fc(73), lcb(73), fc(74), lcb(74), lists, lfo_lsid)
        allocate (images(0), lfo_used(size(lfo_lsid)))
        lfo_used = .false.
        depth = 0
        in_code = .false.
        body = document_body()
        call package(body, sect, base_font, numbering_xml(), images, out)
    contains
        integer function fc(i)
            integer, intent(in) :: i
            fc = lei32(wd, blob + 8 * i)
        end function fc

        integer function lcb(i)
            integer, intent(in) :: i
            lcb = lei32(wd, blob + 8 * i + 4)
        end function lcb

        function document_body() result(xml)
            !! The paragraphs and tables of the main text as WordprocessingML.
            character(len=:), allocatable :: xml
            type(builder_t) :: b, cell, row, table
            type(pap_t) :: pp
            integer :: cp, start, n_cells
            logical :: in_table
            integer, allocatable :: widths(:)
            start = 0
            in_table = .false.
            n_cells = 0
            cp = 0
            do while (cp < ncp)
                select case (chars(cp + 1))
                case (13, 7)
                    pp = pap_at(fcs(cp + 1))
                    if (chars(cp + 1) == 7 .and. pp%ttp) then
                        ! the end of a row: its cells, as wide as the row says
                        widths = cell_widths(pp, n_cells)
                        if (.not. in_table) then
                            call table%add("<w:tbl><w:tblPr><w:tblW w:w=""0"" w:type=""auto""/><w:tblBorders>" // &
                                edges() // "</w:tblBorders></w:tblPr><w:tblGrid>")
                            do k = 1, size(widths)
                                call table%add("<w:gridCol w:w=""" // itoa(widths(k)) // """/>")
                            end do
                            call table%add("</w:tblGrid>")
                            in_table = .true.
                        end if
                        call table%add("<w:tr>" // row%str() // "</w:tr>")
                        call row%clear()
                        n_cells = 0
                    else
                        call cell%add(paragraph(start, cp, pp))
                        if (chars(cp + 1) == 7 .or. .not. pp%in_table) then
                            if (pp%in_table) then
                                n_cells = n_cells + 1
                                call row%add("<w:tc>" // cell%str() // "</w:tc>")
                            else
                                if (in_table) then
                                    call b%add(table%str() // "</w:tbl>")
                                    call table%clear()
                                    in_table = .false.
                                end if
                                call b%add(cell%str())
                            end if
                            call cell%clear()
                        end if
                    end if
                    start = cp + 1
                end select
                cp = cp + 1
            end do
            if (in_table) call b%add(table%str() // "</w:tbl>")
            if (len(cell%str()) > 0) call b%add(cell%str())
            xml = b%str()
        end function document_body

        function edges() result(s)
            character(len=:), allocatable :: s
            character(len=7), parameter :: SIDES(6) = [character(len=7) :: "top", "left", "bottom", "right", &
                "insideH", "insideV"]
            integer :: q
            s = ""
            do q = 1, 6
                s = s // "<w:" // trim(SIDES(q)) // " w:val=""single"" w:sz=""4"" w:space=""0"" w:color=""auto""/>"
            end do
        end function edges

        function cell_widths(pp, n) result(w)
            type(pap_t), intent(in) :: pp
            integer, intent(in) :: n
            integer, allocatable :: w(:)
            integer :: q
            if (allocated(pp%edges)) then
                if (size(pp%edges) >= 2) then
                    w = [(max(1, pp%edges(q + 1) - pp%edges(q)), q = 1, size(pp%edges) - 1)]
                    return
                end if
            end if
            w = [(9000 / max(1, n), q = 1, max(1, n))]
        end function cell_widths

        function paragraph(lo, hi, pp) result(xml)
            !! Characters lo..hi-1 (the mark at hi) as a paragraph.
            integer, intent(in) :: lo, hi
            type(pap_t), intent(in) :: pp
            character(len=:), allocatable :: xml
            type(builder_t) :: b, run
            type(chp_t) :: now, c
            character(len=:), allocatable :: name
            integer :: q, ch
            logical :: open
            call b%add("<w:p><w:pPr>")
            name = ""
            if (pp%istd >= 0 .and. pp%istd < size(styles)) name = styles(pp%istd + 1)%name
            if (len(style_id(name)) > 0) call b%add("<w:pStyle w:val=""" // style_id(name) // """/>")
            if (pp%ilfo >= 1 .and. pp%ilfo <= size(lfo_lsid)) then
                call b%add("<w:numPr><w:ilvl w:val=""" // itoa(max(0, min(8, pp%ilvl))) // """/><w:numId w:val=""" // &
                    itoa(pp%ilfo) // """/></w:numPr>")
                lfo_used(pp%ilfo) = .true.
            end if
            if (pp%before /= NONE .or. pp%after /= NONE .or. pp%line /= NONE) then
                call b%add("<w:spacing")
                if (pp%before /= NONE) call b%add(" w:before=""" // itoa(pp%before) // """")
                if (pp%after /= NONE) call b%add(" w:after=""" // itoa(pp%after) // """")
                if (pp%line /= NONE) then
                    if (pp%line_rule == 1) then
                        call b%add(" w:line=""" // itoa(abs(pp%line)) // """ w:lineRule=""auto""")
                    else if (pp%line < 0) then
                        call b%add(" w:line=""" // itoa(-pp%line) // """ w:lineRule=""exact""")
                    else
                        call b%add(" w:line=""" // itoa(pp%line) // """ w:lineRule=""atLeast""")
                    end if
                end if
                call b%add("/>")
            end if
            if (pp%left /= NONE .or. pp%right /= NONE .or. pp%first /= NONE) then
                call b%add("<w:ind")
                if (pp%left /= NONE) call b%add(" w:left=""" // itoa(pp%left) // """")
                if (pp%right /= NONE) call b%add(" w:right=""" // itoa(pp%right) // """")
                if (pp%first /= NONE) then
                    if (pp%first < 0) then
                        call b%add(" w:hanging=""" // itoa(-pp%first) // """")
                    else
                        call b%add(" w:firstLine=""" // itoa(pp%first) // """")
                    end if
                end if
                call b%add("/>")
            end if
            if (pp%contextual) call b%add("<w:contextualSpacing/>")
            select case (pp%jc)
            case (1); call b%add("<w:jc w:val=""center""/>")
            case (2); call b%add("<w:jc w:val=""right""/>")
            case (3); call b%add("<w:jc w:val=""both""/>")
            end select
            ! the paragraph mark's look, which list numbers take
            if (hi >= 0 .and. hi < ncp) call b%add(rpr(chp_at(fcs(hi + 1), pp%istd)))
            call b%add("</w:pPr>")
            open = .false.
            do q = lo, hi - 1
                ch = chars(q + 1)
                ! fields: the code left out, the result shown
                select case (ch)
                case (19)
                    depth = min(depth + 1, 16)
                    in_code(depth) = .true.
                    cycle
                case (20)
                    if (depth > 0) in_code(depth) = .false.
                    cycle
                case (21)
                    if (depth > 0) then
                        in_code(depth) = .false.
                        depth = depth - 1
                    end if
                    cycle
                end select
                if (depth > 0) then
                    if (any(in_code(1:depth))) cycle
                end if
                c = chp_at(fcs(q + 1), pp%istd)
                if (ch == 1 .and. c%special .and. c%pic >= 0) then
                    ! an inline picture, in a run of its own
                    if (open) call b%add(run%str() // "</w:r>")
                    open = .false.
                    call b%add(picture_run(c%pic))
                    cycle
                end if
                if (ch == 1 .or. ch == 8 .or. ch == 2 .or. ch == 5 .or. ch == 31) cycle
                if (c%vanish) cycle
                if (.not. open .or. .not. same(c, now)) then
                    if (open) call b%add(run%str() // "</w:r>")
                    call run%clear()
                    call run%add("<w:r>" // rpr(c))
                    now = c
                    open = .true.
                end if
                select case (ch)
                case (9); call run%add("<w:tab/>")
                case (11); call run%add("<w:br/>")
                case (12); call run%add("<w:br w:type=""page""/>")
                case (14); call run%add("<w:br w:type=""column""/>")
                case (30); call run%add("<w:noBreakHyphen/>")
                case default
                    call run%add("<w:t xml:space=""preserve"">" // xml_text(ch) // "</w:t>")
                end select
            end do
            if (open) call b%add(run%str() // "</w:r>")
            call b%add("</w:p>")
            xml = b%str()
            ! adjacent text elements of one run joined
            xml = joined(xml)
        end function paragraph

        function picture_run(at) result(xml)
            !! The picture at byte `at` of the Data stream (PICF, then
            !! OfficeArt records holding its BLIP) as an inline drawing, at
            !! the size the PICF gives (twips times the scale in per mille).
            integer, intent(in) :: at
            character(len=:), allocatable :: xml, ext
            integer :: lcb_, cbh, w, h, start, n
            integer(int8), allocatable :: img(:)
            type(image_t), allocatable :: grown(:)
            xml = ""
            if (.not. allocated(data)) return
            if (at < 0 .or. at + 68 > size(data)) return
            lcb_ = lei32(data, at)
            cbh = le16(data, at + 4)
            w = nint(real(le16(data, at + 28)) * real(le16(data, at + 32)) / 1000.0)
            h = nint(real(le16(data, at + 30)) * real(le16(data, at + 34)) / 1000.0)
            start = at + cbh
            ! a named picture (mm 0x66) has its name first
            if (le16(data, at + 6) == 102) start = start + 1 + iand(int(data(min(size(data), start + 1))), 255)
            call find_blip(data, start, min(size(data), at + lcb_), img, ext)
            if (.not. allocated(img)) return
            if (w <= 0 .or. h <= 0) return
            n = size(images) + 1
            allocate (grown(n))
            grown(1:n - 1) = images
            grown(n)%ext = ext
            grown(n)%bytes = img
            call move_alloc(grown, images)
            xml = '<w:r><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="' // &
                itoa(w * 635) // '" cy="' // itoa(h * 635) // '"/><wp:docPr id="' // itoa(n) // '" name="Picture ' // &
                itoa(n) // '"/><a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main">' // &
                '<a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic ' // &
                'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:nvPicPr><pic:cNvPr ' // &
                'id="' // itoa(n) // '" name="image' // itoa(n) // '.' // ext // '"/><pic:cNvPicPr/></pic:nvPicPr>' // &
                '<pic:blipFill><a:blip r:embed="rIdImage' // itoa(n) // '"/><a:stretch><a:fillRect/></a:stretch>' // &
                '</pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="' // itoa(w * 635) // '" cy="' // &
                itoa(h * 635) // '"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic>' // &
                '</a:graphicData></a:graphic></wp:inline></w:drawing></w:r>'
        end function picture_run

        function numbering_xml() result(xml)
            !! The lists the paragraphs use, one numbering each, so each list
            !! counts from its start.
            character(len=:), allocatable :: xml
            integer :: q, j, lv, left, hang, start
            character(len=:), allocatable :: fmt, text
            xml = ""
            do q = 1, size(lfo_lsid)
                if (.not. lfo_used(q)) cycle
                j = 0
                do lv = 1, size(lists)
                    if (lists(lv)%lsid == lfo_lsid(q)) j = lv
                end do
                xml = xml // '<w:abstractNum w:abstractNumId="' // itoa(q) // '"><w:multiLevelType ' // &
                    'w:val="hybridMultilevel"/>'
                do lv = 1, 9
                    fmt = "decimal"
                    text = "%" // itoa(lv) // "."
                    left = 720 * lv
                    hang = 360
                    start = 1
                    if (j > 0) then
                        fmt = number_format(lists(j)%nfc(lv))
                        text = trim(lists(j)%text(lv))
                        start = lists(j)%start(lv)
                        if (lists(j)%left(lv) >= 0) left = lists(j)%left(lv)
                        if (lists(j)%first(lv) < 0) hang = -lists(j)%first(lv)
                    end if
                    ! a simple list's other levels, or a level without text
                    if (len(text) == 0) then
                        if (fmt == "bullet") then
                            text = "&#8226;"
                        else
                            text = "%" // itoa(lv) // "."
                        end if
                    end if
                    xml = xml // '<w:lvl w:ilvl="' // itoa(lv - 1) // '"><w:start w:val="' // itoa(start) // &
                        '"/><w:numFmt w:val="' // fmt // '"/><w:lvlText w:val="' // text // &
                        '"/><w:lvlJc w:val="left"/><w:pPr><w:ind w:left="' // itoa(left) // '" w:hanging="' // &
                        itoa(hang) // '"/></w:pPr>'
                    if (fmt == "bullet" .and. index(text, "&#61") == 1) then
                        xml = xml // '<w:rPr><w:rFonts w:ascii="Symbol" w:hAnsi="Symbol" w:hint="default"/></w:rPr>'
                    else if (fmt == "bullet") then
                        xml = xml // '<w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/></w:rPr>'
                    end if
                    xml = xml // '</w:lvl>'
                end do
                xml = xml // '</w:abstractNum>'
            end do
            do q = 1, size(lfo_lsid)
                if (.not. lfo_used(q)) cycle
                xml = xml // '<w:num w:numId="' // itoa(q) // '"><w:abstractNumId w:val="' // itoa(q) // '"/></w:num>'
            end do
        end function numbering_xml

        function rpr(c) result(s)
            type(chp_t), intent(in) :: c
            character(len=:), allocatable :: s
            s = ""
            if (c%font >= 0 .and. c%font < size(fonts)) then
                if (len_trim(fonts(c%font + 1)) > 0) s = s // "<w:rFonts w:ascii=""" // &
                    trim(fonts(c%font + 1)) // """ w:hAnsi=""" // trim(fonts(c%font + 1)) // &
                    """ w:cs=""" // trim(fonts(c%font + 1)) // """/>"
            end if
            if (c%bold == 1) s = s // "<w:b/>"
            if (c%italic == 1) s = s // "<w:i/>"
            if (c%strike == 1) s = s // "<w:strike/>"
            if (c%color >= 0) s = s // "<w:color w:val=""" // hex6(c%color) // """/>"
            if (c%hps > 0) s = s // "<w:sz w:val=""" // itoa(c%hps) // """/><w:szCs w:val=""" // itoa(c%hps) // """/>"
            if (c%underline > 0) s = s // "<w:u w:val=""" // trim(underline_name(c%underline)) // """/>"
            if (len(s) > 0) s = "<w:rPr>" // s // "</w:rPr>"
        end function rpr

        type(chp_t) function chp_at(at, istd) result(c)
            !! The character properties at file offset `at` in a paragraph of
            !! style istd: the style's, then the run's own.
            integer, intent(in) :: at, istd
            integer :: j
            c = chp_t()
            call style_chp(istd, c, 0)
            ! the paragraph style's character defaults, then the run's own
            j = find_run(chpx, at)
            if (j > 0) then
                if (allocated(chpx(j)%grpprl)) call apply_chp(chpx(j)%grpprl, c)
            end if
        end function chp_at

        recursive subroutine style_chp(istd, c, depth_)
            integer, intent(in) :: istd, depth_
            type(chp_t), intent(inout) :: c
            if (istd < 0 .or. istd >= size(styles) .or. depth_ > 10) return
            if (styles(istd + 1)%base /= 4095) call style_chp(styles(istd + 1)%base, c, depth_ + 1)
            if (allocated(styles(istd + 1)%chpx)) call apply_chp(styles(istd + 1)%chpx, c)
        end subroutine style_chp

        recursive subroutine style_pap(istd, p, depth_)
            integer, intent(in) :: istd, depth_
            type(pap_t), intent(inout) :: p
            if (istd < 0 .or. istd >= size(styles) .or. depth_ > 10) return
            if (styles(istd + 1)%base /= 4095) call style_pap(styles(istd + 1)%base, p, depth_ + 1)
            if (allocated(styles(istd + 1)%papx)) call apply_pap(styles(istd + 1)%papx, p)
        end subroutine style_pap

        type(pap_t) function pap_at(at) result(p)
            !! The properties of the paragraph whose mark is at file offset `at`.
            integer, intent(in) :: at
            integer :: j
            p = pap_t()
            j = find_run(papx, at)
            if (j == 0) return
            p%istd = papx(j)%istd
            call style_pap(p%istd, p, 0)
            p%in_table = .false.
            p%ttp = .false.
            if (allocated(papx(j)%grpprl)) call apply_pap(papx(j)%grpprl, p)
        end function pap_at
    end subroutine doc_to_docx

    integer function find_run(runs, at) result(j)
        !! The run holding file offset `at` (0: none), by bisection.
        type(run_t), intent(in) :: runs(:)
        integer, intent(in) :: at
        integer :: lo, hi, mid
        j = 0
        lo = 1
        hi = size(runs)
        do while (lo <= hi)
            mid = (lo + hi) / 2
            if (at < runs(mid)%lo) then
                hi = mid - 1
            else if (at >= runs(mid)%hi) then
                lo = mid + 1
            else
                j = mid
                return
            end if
        end do
    end function find_run

    logical function same(a, b)
        type(chp_t), intent(in) :: a, b
        same = a%bold == b%bold .and. a%italic == b%italic .and. a%underline == b%underline .and. &
            a%strike == b%strike .and. a%hps == b%hps .and. a%color == b%color .and. a%font == b%font .and. &
            (a%vanish .eqv. b%vanish)
    end function same

    function joined(xml) result(s)
        !! Neighbouring w:t elements of a run as one.
        character(*), intent(in) :: xml
        character(len=:), allocatable :: s
        character(*), parameter :: SEAM = '</w:t><w:t xml:space="preserve">'
        integer :: k
        s = xml
        do
            k = index(s, SEAM)
            if (k == 0) exit
            s = s(1:k - 1) // s(k + len(SEAM):)
        end do
    end function joined

    function style_id(name) result(id)
        !! The id of a built-in style that keeps its meaning (headings, title).
        character(*), intent(in) :: name
        character(len=:), allocatable :: id
        id = ""
        if (len(name) == 9) then
            if (lower(name(1:8)) == "heading " .and. scan(name(9:9), "123456789") == 1) id = "Heading" // name(9:9)
        end if
        if (lower(name) == "title") id = "Title"
        if (lower(name) == "subtitle") id = "Subtitle"
    end function style_id

    pure function lower(t) result(u)
        character(*), intent(in) :: t
        character(len=len(t)) :: u
        integer :: k
        u = t
        do k = 1, len(t)
            if (t(k:k) >= "A" .and. t(k:k) <= "Z") u(k:k) = achar(iachar(t(k:k)) + 32)
        end do
    end function lower

    function hex6(rgb) result(s)
        integer, intent(in) :: rgb
        character(len=6) :: s
        write (s, '(z6.6)') rgb
    end function hex6

    function underline_name(kul) result(s)
        integer, intent(in) :: kul
        character(len=16) :: s
        select case (kul)
        case (2); s = "words"
        case (3); s = "double"
        case (4); s = "dotted"
        case (6); s = "thick"
        case (7); s = "dash"
        case (11); s = "wave"
        case default; s = "single"
        end select
    end function underline_name

    integer function sprm_size(b, at) result(n)
        !! The size of the operand of the sprm at byte offset `at`, and where
        !! a variable one starts: the operand follows a length byte (a 2-byte
        !! length for sprmTDefTable and sprmPChgTabs).
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        integer :: sprm, spra
        sprm = le16(b, at)
        spra = ishft(sprm, -13)
        select case (spra)
        case (0, 1); n = 1
        case (2, 4, 5); n = 2
        case (3); n = 4
        case (7); n = 3
        case default
            if (sprm == int(z'D608') .or. sprm == int(z'D606')) then
                n = le16(b, at + 2) + 1
            else
                n = iand(int(b(min(size(b), at + 3))), 255) + 1
            end if
        end select
    end function sprm_size

    subroutine apply_chp(g, c)
        !! The character sprms of grpprl g on c.
        integer(int8), intent(in) :: g(:)
        type(chp_t), intent(inout) :: c
        integer :: at, sprm, n, v
        at = 0
        do while (at + 2 <= size(g))
            sprm = le16(g, at)
            n = sprm_size(g, at)
            v = 0
            if (at + 3 <= size(g)) v = iand(int(g(at + 3)), 255)
            select case (sprm)
            case (int(z'0835')); c%bold = toggle(v, c%bold)
            case (int(z'0836')); c%italic = toggle(v, c%italic)
            case (int(z'0837')); c%strike = toggle(v, c%strike)
            case (int(z'083C')); c%vanish = toggle(v, merge(1, 0, c%vanish)) == 1
            case (int(z'4A43')); c%hps = le16(g, at + 2)
            case (int(z'2A3E')); c%underline = v
            case (int(z'2A42')); if (v > 0) c%color = ico(v)
            case (int(z'6870'))
                if (iand(int(g(min(size(g), at + 6))), 255) /= 255) &
                    c%color = iand(int(g(at + 3)), 255) * 65536 + iand(int(g(at + 4)), 255) * 256 + &
                    iand(int(g(at + 5)), 255)
            case (int(z'4A4F')); c%font = le16(g, at + 2)
            case (int(z'6A03')); c%pic = lei32(g, at + 2)
            case (int(z'0855')); c%special = v /= 0
            end select
            at = at + 2 + n
        end do
    end subroutine apply_chp

    integer function toggle(v, old) result(r)
        !! A toggle property: 0 off, 1 on, 0x80 as the style, 0x81 the opposite.
        integer, intent(in) :: v, old
        select case (v)
        case (0, 1); r = v
        case (128); r = old
        case (129); r = merge(0, 1, old == 1)
        case default; r = old
        end select
    end function toggle

    integer function ico(k) result(rgb)
        !! Word's 16 colours.
        integer, intent(in) :: k
        integer, parameter :: TABLE(16) = [int(z'000000'), int(z'0000FF'), int(z'00FFFF'), int(z'00FF00'), &
            int(z'FF00FF'), int(z'FF0000'), int(z'FFFF00'), int(z'FFFFFF'), int(z'000080'), int(z'008080'), &
            int(z'008000'), int(z'800080'), int(z'800000'), int(z'808000'), int(z'808080'), int(z'C0C0C0')]
        rgb = -1
        if (k >= 1 .and. k <= 16) rgb = TABLE(k)
    end function ico

    subroutine apply_pap(g, p)
        !! The paragraph sprms of grpprl g on p.
        integer(int8), intent(in) :: g(:)
        type(pap_t), intent(inout) :: p
        integer :: at, sprm, n, v, k, cells
        at = 0
        do while (at + 2 <= size(g))
            sprm = le16(g, at)
            n = sprm_size(g, at)
            v = 0
            if (at + 3 <= size(g)) v = iand(int(g(at + 3)), 255)
            select case (sprm)
            case (int(z'2403'), int(z'2461')); p%jc = v
            case (int(z'2416')); p%in_table = v /= 0
            case (int(z'2417')); p%ttp = v /= 0
            case (int(z'840F'), int(z'845E')); p%left = s16(le16(g, at + 2))
            case (int(z'840E'), int(z'845D')); p%right = s16(le16(g, at + 2))
            case (int(z'8411'), int(z'8460')); p%first = s16(le16(g, at + 2))
            case (int(z'A413')); p%before = le16(g, at + 2)
            case (int(z'A414')); p%after = le16(g, at + 2)
            case (int(z'6412'))
                p%line = s16(le16(g, at + 2))
                p%line_rule = le16(g, at + 4)
            case (int(z'6649')); if (lei32(g, at + 2) > 0) p%in_table = .true.
            case (int(z'460B')); p%ilfo = le16(g, at + 2)
            case (int(z'246D')); p%contextual = v /= 0
            case (int(z'260A')); p%ilvl = v
            case (int(z'D608'))
                ! sprmTDefTable: the cells' edges
                cells = iand(int(g(min(size(g), at + 5))), 255)
                if (allocated(p%edges)) deallocate (p%edges)
                allocate (p%edges(cells + 1))
                do k = 0, cells
                    p%edges(k + 1) = s16(le16(g, at + 5 + 2 * k))
                end do
            end select
            at = at + 2 + n
        end do
    end subroutine apply_pap

    integer function s16(u)
        integer, intent(in) :: u
        s16 = u
        if (u >= 32768) s16 = u - 65536
    end function s16

    subroutine read_text(wd, tbl, fc_clx, lcb_clx, ccp, chars, fcs, n)
        !! The main text's characters and the file offset of each, from the
        !! piece table in the Clx.
        integer(int8), intent(in) :: wd(:), tbl(:)
        integer, intent(in) :: fc_clx, lcb_clx, ccp
        integer, allocatable, intent(out) :: chars(:), fcs(:)
        integer, intent(out) :: n
        integer :: at, lcb, npc, k, cp0, cp1, fcv, j, q
        logical :: compressed
        allocate (chars(max(0, ccp)), fcs(max(0, ccp)))
        n = 0
        at = fc_clx
        do while (at < fc_clx + lcb_clx .and. at < size(tbl))
            select case (iand(int(tbl(at + 1)), 255))
            case (1)
                at = at + 3 + le16(tbl, at + 1)
            case (2)
                lcb = lei32(tbl, at + 1)
                at = at + 5
                npc = (lcb - 4) / 12
                do k = 0, npc - 1
                    cp0 = lei32(tbl, at + 4 * k)
                    cp1 = lei32(tbl, at + 4 * (k + 1))
                    fcv = lei32(tbl, at + 4 * (npc + 1) + 8 * k + 2)
                    compressed = btest(fcv, 30)
                    fcv = iand(fcv, int(z'3FFFFFFF'))
                    if (compressed) fcv = fcv / 2
                    do j = cp0, min(cp1, ccp) - 1
                        if (n >= ccp) exit
                        q = j - cp0
                        n = n + 1
                        if (compressed) then
                            fcs(n) = fcv + q
                            chars(n) = cp1252(int(wd(min(size(wd), fcv + q + 1))))
                        else
                            fcs(n) = fcv + 2 * q
                            chars(n) = le16(wd, fcv + 2 * q)
                        end if
                    end do
                end do
                exit
            case default
                exit
            end select
        end do
    end subroutine read_text

    subroutine read_bins(wd, tbl, fc_plc, lcb_plc, paragraphs, runs)
        !! The runs of character (or paragraph) properties from the FKP pages
        !! the bin table points to, in file order.
        integer(int8), intent(in) :: wd(:), tbl(:)
        integer, intent(in) :: fc_plc, lcb_plc
        logical, intent(in) :: paragraphs
        type(run_t), allocatable, intent(out) :: runs(:)
        integer :: n, k, pn, page, crun, j, off, cb, nr
        type(run_t), allocatable :: grown(:)
        allocate (runs(0))
        nr = 0
        n = (lcb_plc - 4) / 8
        do k = 0, n - 1
            pn = iand(lei32(tbl, fc_plc + 4 * (n + 1) + 4 * k), int(z'3FFFFF'))
            page = pn * 512
            if (page + 512 > size(wd)) cycle
            crun = iand(int(wd(page + 512)), 255)
            allocate (grown(nr + crun))
            grown(1:nr) = runs(1:nr)
            call move_alloc(grown, runs)
            do j = 0, crun - 1
                nr = nr + 1
                runs(nr)%lo = lei32(wd, page + 4 * j)
                runs(nr)%hi = lei32(wd, page + 4 * (j + 1))
                if (paragraphs) then
                    off = 2 * iand(int(wd(page + 4 * (crun + 1) + 13 * j + 1)), 255)
                    if (off == 0) then
                        allocate (runs(nr)%grpprl(0))
                        cycle
                    end if
                    cb = iand(int(wd(page + off + 1)), 255)
                    if (cb == 0) then
                        cb = 2 * iand(int(wd(page + off + 2)), 255)
                        off = off + 2
                    else
                        cb = 2 * cb - 1
                        off = off + 1
                    end if
                    runs(nr)%istd = le16(wd, page + off)
                    runs(nr)%grpprl = wd(page + off + 3:page + off + max(2, cb))
                else
                    off = 2 * iand(int(wd(page + 4 * (crun + 1) + j + 1)), 255)
                    if (off == 0) then
                        allocate (runs(nr)%grpprl(0))
                        cycle
                    end if
                    cb = iand(int(wd(page + off + 1)), 255)
                    runs(nr)%grpprl = wd(page + off + 2:page + off + 1 + cb)
                end if
            end do
        end do
        runs = runs(1:nr)
        call sort_runs(runs)
    end subroutine read_bins

    subroutine sort_runs(runs)
        type(run_t), intent(inout) :: runs(:)
        type(run_t) :: t
        integer :: i, j
        do i = 2, size(runs)
            t = runs(i)
            j = i - 1
            do while (j >= 1)
                if (runs(j)%lo <= t%lo) exit
                runs(j + 1) = runs(j)
                j = j - 1
            end do
            runs(j + 1) = t
        end do
    end subroutine sort_runs

    subroutine read_styles(tbl, fc_st, lcb_st, styles, ftc)
        !! The style sheet: each style's name, base and property exceptions,
        !! and the standard font's index (ftc, -1 for none).
        integer(int8), intent(in) :: tbl(:)
        integer, intent(in) :: fc_st, lcb_st
        type(style_t), allocatable, intent(out) :: styles(:)
        integer, intent(out) :: ftc
        integer :: cb_stshi, cstd, cb_base, at, k, cb, sgc, cupx, name_at, cch, q, u, upx_at, used
        character(len=:), allocatable :: name
        allocate (styles(0))
        ftc = -1
        if (lcb_st <= 0 .or. fc_st + lcb_st > size(tbl)) return
        cb_stshi = le16(tbl, fc_st)
        if (cb_stshi >= 14) ftc = le16(tbl, fc_st + 2 + 12)
        cstd = le16(tbl, fc_st + 2)
        cb_base = le16(tbl, fc_st + 4)
        deallocate (styles)
        allocate (styles(cstd))
        at = fc_st + 2 + cb_stshi
        do k = 1, cstd
            cb = le16(tbl, at)
            styles(k)%name = ""
            if (cb > 0) then
                sgc = iand(le16(tbl, at + 2 + 2), 15)
                styles(k)%base = ishft(le16(tbl, at + 2 + 2), -4)
                cupx = iand(le16(tbl, at + 2 + 4), 15)
                name_at = at + 2 + cb_base
                cch = le16(tbl, name_at)
                name = ""
                do q = 0, cch - 1
                    u = le16(tbl, name_at + 2 + 2 * q)
                    if (u < 128) then
                        name = name // achar(u)
                    else
                        name = name // xml_text(u)
                    end if
                end do
                styles(k)%name = name
                upx_at = name_at + 2 + 2 * (cch + 1)
                ! the property exceptions: a paragraph style's paragraph ones
                ! (with its istd first) then character ones, a character
                ! style's character ones
                if (sgc == 1 .and. cupx >= 1) then
                    used = le16(tbl, upx_at)
                    if (used >= 2) styles(k)%papx = tbl(upx_at + 2 + 2 + 1:upx_at + 2 + used)
                    upx_at = upx_at + 2 + used + mod(used, 2)
                    if (cupx >= 2) then
                        used = le16(tbl, upx_at)
                        styles(k)%chpx = tbl(upx_at + 2 + 1:upx_at + 2 + used)
                    end if
                else if (sgc == 2 .and. cupx >= 1) then
                    used = le16(tbl, upx_at)
                    styles(k)%chpx = tbl(upx_at + 2 + 1:upx_at + 2 + used)
                end if
            end if
            at = at + 2 + cb
        end do
    end subroutine read_styles

    subroutine read_lists(tbl, fc_lst, lcb_lst, fc_lfo, lcb_lfo, lists, lfo_lsid)
        !! The lists (PlfLst: each LSTF, then each list's levels, LVLF with
        !! its paragraph and character properties and number text) and the
        !! list of each format override (PlfLfo: its list's id).
        integer(int8), intent(in) :: tbl(:)
        integer, intent(in) :: fc_lst, lcb_lst, fc_lfo, lcb_lfo
        type(list_t), allocatable, intent(out) :: lists(:)
        integer, allocatable, intent(out) :: lfo_lsid(:)
        integer :: n, k, at, lv, levels, cbp, cbc, cch, u, q
        logical, allocatable :: simple(:)
        type(pap_t) :: p
        character(len=:), allocatable :: text
        allocate (lists(0), lfo_lsid(0))
        if (lcb_lst > 2 .and. fc_lst + lcb_lst <= size(tbl)) then
            n = le16(tbl, fc_lst)
            deallocate (lists)
            allocate (lists(n), simple(n))
            do k = 1, n
                at = fc_lst + 2 + 28 * (k - 1)
                lists(k)%lsid = lei32(tbl, at)
                simple(k) = btest(iand(int(tbl(at + 26 + 1)), 255), 0)
            end do
            ! the levels follow the lists
            at = fc_lst + 2 + 28 * n
            do k = 1, n
                levels = merge(1, 9, simple(k))
                do lv = 1, levels
                    if (at + 28 > size(tbl)) exit
                    lists(k)%start(lv) = lei32(tbl, at)
                    lists(k)%nfc(lv) = iand(int(tbl(at + 4 + 1)), 255)
                    cbc = iand(int(tbl(at + 24 + 1)), 255)
                    cbp = iand(int(tbl(at + 25 + 1)), 255)
                    p = pap_t()
                    if (cbp > 0) call apply_pap(tbl(at + 28 + 1:at + 28 + cbp), p)
                    if (p%left /= NONE) lists(k)%left(lv) = p%left
                    if (p%first /= NONE) lists(k)%first(lv) = p%first
                    at = at + 28 + cbp + cbc
                    ! the number text: placeholders 0..8 stand for the levels' numbers
                    cch = le16(tbl, at)
                    text = ""
                    do q = 0, cch - 1
                        u = le16(tbl, at + 2 + 2 * q)
                        if (u < 9) then
                            text = text // "%" // itoa(u + 1)
                        else if (u >= 61440) then
                            ! a symbol font's character, as Word writes Symbol's bullet
                            text = text // "&#" // itoa(u) // ";"
                        else
                            text = text // xml_text(u)
                        end if
                    end do
                    lists(k)%text(lv) = text
                    at = at + 2 + 2 * cch
                end do
            end do
        end if
        if (lcb_lfo > 4 .and. fc_lfo + lcb_lfo <= size(tbl)) then
            n = lei32(tbl, fc_lfo)
            if (n < 0 .or. n > 10000) return
            deallocate (lfo_lsid)
            allocate (lfo_lsid(n))
            do k = 1, n
                lfo_lsid(k) = lei32(tbl, fc_lfo + 4 + 16 * (k - 1))
            end do
        end if
    end subroutine read_lists

    function number_format(nfc) result(s)
        integer, intent(in) :: nfc
        character(len=:), allocatable :: s
        select case (nfc)
        case (1); s = "upperRoman"
        case (2); s = "lowerRoman"
        case (3); s = "upperLetter"
        case (4); s = "lowerLetter"
        case (23); s = "bullet"
        case default; s = "decimal"
        end select
    end function number_format

    subroutine read_fonts(tbl, fc_f, lcb_f, fonts)
        !! The font table's names, by font index.
        integer(int8), intent(in) :: tbl(:)
        integer, intent(in) :: fc_f, lcb_f
        character(len=64), allocatable, intent(out) :: fonts(:)
        integer :: n, at, k, cb, q, u
        allocate (fonts(0))
        if (lcb_f <= 0 .or. fc_f + lcb_f > size(tbl)) return
        n = le16(tbl, fc_f)
        deallocate (fonts)
        allocate (fonts(n))
        fonts = ""
        at = fc_f + 4
        do k = 1, n
            cb = iand(int(tbl(at + 1)), 255)
            do q = 0, 31
                u = le16(tbl, at + 1 + 39 + 2 * q)
                if (u == 0 .or. 40 + 2 * q >= cb) exit
                if (u < 128) fonts(k)(q + 1:q + 1) = achar(u)
            end do
            at = at + 1 + cb
        end do
    end subroutine read_fonts

    function section(wd, tbl, fc_sed, lcb_sed) result(xml)
        !! The last section's page size and margins as w:sectPr.
        integer(int8), intent(in) :: wd(:), tbl(:)
        integer, intent(in) :: fc_sed, lcb_sed
        character(len=:), allocatable :: xml
        integer :: n, fc_sepx, cb, at, sprm, w, h, l, r, t, bm
        w = 12240
        h = 15840
        l = 1800
        r = 1800
        t = 1440
        bm = 1440
        n = (lcb_sed - 4) / 16
        if (n > 0) then
            fc_sepx = lei32(tbl, fc_sed + 4 * (n + 1) + 12 * (n - 1) + 2)
            if (fc_sepx > 0 .and. fc_sepx < size(wd)) then
                cb = le16(wd, fc_sepx)
                at = fc_sepx + 2
                do while (at + 2 <= fc_sepx + 2 + cb)
                    sprm = le16(wd, at)
                    select case (sprm)
                    case (int(z'B01F')); w = le16(wd, at + 2)
                    case (int(z'B020')); h = le16(wd, at + 2)
                    case (int(z'B021')); l = le16(wd, at + 2)
                    case (int(z'B022')); r = le16(wd, at + 2)
                    case (int(z'9023')); t = abs(s16(le16(wd, at + 2)))
                    case (int(z'9024')); bm = abs(s16(le16(wd, at + 2)))
                    end select
                    at = at + 2 + sprm_size(wd, at)
                end do
            end if
        end if
        xml = "<w:sectPr><w:pgSz w:w=""" // itoa(w) // """ w:h=""" // itoa(h) // """" // &
            trim(merge(" w:orient=""landscape""", "                     ", w > h)) // "/><w:pgMar w:top=""" // itoa(t) // &
            """ w:right=""" // itoa(r) // """ w:bottom=""" // itoa(bm) // """ w:left=""" // itoa(l) // &
            """ w:header=""720"" w:footer=""720"" w:gutter=""0""/></w:sectPr>"
    end function section

    subroutine package(body, sect, font, numbering, images, out)
        !! The parts of a Word document around the body, `font` the default,
        !! with the lists' numbering and the pictures.
        character(*), intent(in) :: body, sect, font, numbering
        type(image_t), intent(in) :: images(:)
        integer(int8), allocatable, intent(out) :: out(:)
        type(zip_writer_t) :: z
        character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: REL = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(len=:), allocatable :: styles, rels
        integer :: k
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ' // &
            'ContentType="image/png"/><Default Extension="jpeg" ContentType="image/jpeg"/><Default Extension="bmp" ' // &
            'ContentType="image/bmp"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.' // &
            'wordprocessingml.document.main+xml"/><Override PartName="/word/styles.xml" ContentType="application/' // &
            'vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/><Override PartName="/word/numbering.xml" ' // &
            'ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship ' // &
            'Id="rId1" Type="' // REL // 'officeDocument" Target="word/document.xml"/></Relationships>'))
        rels = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // REL // &
            'styles" Target="styles.xml"/><Relationship Id="rId2" Type="' // REL // 'numbering" ' // &
            'Target="numbering.xml"/>'
        do k = 1, size(images)
            rels = rels // '<Relationship Id="rIdImage' // itoa(k) // '" Type="' // REL // 'image" Target="media/' // &
                'image' // itoa(k) // '.' // images(k)%ext // '"/>'
            call zip_add(z, "word/media/image" // itoa(k) // "." // images(k)%ext, images(k)%bytes, 0)
        end do
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes(rels // '</Relationships>'))
        call zip_add(z, "word/numbering.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<w:numbering ' // W // '>' // numbering // '</w:numbering>'))
        ! headings and the title as styles, their looks on the runs themselves
        styles = '<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/>' // &
            '<w:qFormat/></w:style>' // '<w:style w:type="paragraph" w:styleId="Title"><w:name w:val="Title"/>' // &
            '<w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/></w:style>' // &
            '<w:style w:type="paragraph" w:styleId="Subtitle"><w:name w:val="Subtitle"/>' // &
            '<w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/></w:style>'
        do k = 1, 9
            styles = styles // '<w:style w:type="paragraph" w:styleId="Heading' // itoa(k) // '"><w:name ' // &
                'w:val="heading ' // itoa(k) // '"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/>' // &
                '<w:pPr><w:keepNext/><w:outlineLvl w:val="' // itoa(k - 1) // '"/></w:pPr></w:style>'
        end do
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<w:styles ' // W // '><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="' // font // '" ' // &
            'w:hAnsi="' // font // '" w:cs="' // font // '"/><w:sz w:val="20"/><w:szCs w:val="20"/></w:rPr>' // &
            '</w:rPrDefault><w:pPrDefault/></w:docDefaults>' // styles // '</w:styles>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<w:document ' // W // ' xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"><w:body>' // body // &
            sect // '</w:body></w:document>'))
        call zip_finish(z, out)
    end subroutine package
end module msb_doc
