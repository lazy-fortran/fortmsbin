module msb_ppt
    !! PowerPoint 97-2003 presentations ([MS-PPT]) as PowerPoint
    !! presentations (.pptx): the slides of the last saved edit in order, at
    !! the deck's slide size, each with its title, its body as bullet points
    !! and its other text boxes where they stand.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, builder_t, str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use msb_cfb, only: cfb_t, cfb_open, cfb_stream, le16, le32, lei32
    use msb_text, only: cp1252, xml_text, itoa
    implicit none
    private

    public :: ppt_to_pptx

    integer, parameter :: RT_DOCUMENT = 1000, RT_DOCUMENT_ATOM = 1001, RT_SLIDE = 1006, &
        RT_SLIDE_PERSIST = 1011, RT_SLWT = 4080, RT_TEXT_HEADER = 3999, RT_TEXT_CHARS = 4000, &
        RT_TEXT_BYTES = 4008, RT_USER_EDIT = 4085, RT_PERSIST_DIR = 6002, RT_CLIENT_TEXTBOX = int(z'F00D'), &
        RT_CLIENT_ANCHOR = int(z'F010'), RT_SP_CONTAINER = int(z'F004')

    type :: box_t
        integer :: kind = 4                ! 0 title, 1 body, 4 other ... (TextHeaderAtom)
        character(len=:), allocatable :: text
        integer :: x = -1, y = -1, w = -1, h = -1   ! master units (576 per inch)
    end type box_t

    type :: slide_t
        type(box_t), allocatable :: boxes(:)
        integer :: persist = 0
    end type slide_t

contains

    subroutine ppt_to_pptx(bytes, out, st)
        !! The PowerPoint 97-2003 file `bytes` as the bytes of a presentation.
        integer(int8), intent(in) :: bytes(:)
        integer(int8), allocatable, intent(out) :: out(:)
        type(status_t), intent(out) :: st
        type(cfb_t) :: f
        integer(int8), allocatable :: pd(:), cu(:)
        integer, allocatable :: offsets(:)
        integer :: edit, doc, at, sx, sy
        type(slide_t), allocatable :: slides(:)
        call cfb_open(bytes, f, st)
        if (.not. st%ok()) return
        call cfb_stream(f, "PowerPoint Document", pd, st)
        if (.not. st%ok()) return
        call cfb_stream(f, "Current User", cu, st)
        if (.not. st%ok()) return
        edit = lei32(cu, 16)
        if (edit < 0 .or. edit + 8 > size(pd) .or. le16(pd, edit + 2) /= RT_USER_EDIT) then
            st = status_fail(STD_ERR_FORMAT, "not a PowerPoint 97-2003 presentation")
            return
        end if
        call persist_offsets(pd, edit, offsets)
        doc = lei32(pd, edit + 8 + 16)
        if (doc < 1 .or. doc > size(offsets)) then
            st = status_fail(STD_ERR_FORMAT, "the presentation's document is missing")
            return
        end if
        at = offsets(doc)
        if (at < 0 .or. le16(pd, at + 2) /= RT_DOCUMENT) then
            st = status_fail(STD_ERR_FORMAT, "the presentation's document is missing")
            return
        end if
        sx = 5760
        sy = 4320
        call read_document(pd, at, offsets, sx, sy, slides)
        call package(slides, sx, sy, out)
    end subroutine ppt_to_pptx

    subroutine persist_offsets(pd, first_edit, offsets)
        !! The stream offset of every persist object, the newest edit's first
        !! (offsets(id), -1 where none).
        integer(int8), intent(in) :: pd(:)
        integer, intent(in) :: first_edit
        integer, allocatable, intent(out) :: offsets(:)
        integer :: edit, dir, len_, p, id, n, k, guard
        integer, allocatable :: grown(:)
        allocate (offsets(64))
        offsets = -1
        edit = first_edit
        guard = 0
        do while (edit > 0 .and. edit + 8 <= size(pd) .and. guard < 1000)
            guard = guard + 1
            if (le16(pd, edit + 2) /= RT_USER_EDIT) exit
            dir = lei32(pd, edit + 8 + 12)
            if (dir < 0 .or. dir + 8 > size(pd)) exit
            len_ = lei32(pd, dir + 4)
            p = dir + 8
            do while (p < dir + 8 + len_)
                id = iand(int(le32(pd, p)), int(z'FFFFF'))
                n = int(ishft(le32(pd, p), -20))
                p = p + 4
                do k = 0, n - 1
                    if (id + k > size(offsets)) then
                        allocate (grown(2 * (id + k)))
                        grown = -1
                        grown(1:size(offsets)) = offsets
                        call move_alloc(grown, offsets)
                    end if
                    ! an older edit does not replace what a newer one wrote
                    if (id + k >= 1) then
                        if (offsets(id + k) < 0) offsets(id + k) = lei32(pd, p + 4 * k)
                    end if
                end do
                p = p + 4 * n
            end do
            edit = lei32(pd, edit + 8 + 8)
            if (edit == 0) exit
        end do
    end subroutine persist_offsets

    subroutine read_document(pd, at, offsets, sx, sy, slides)
        !! The slide size and the slides of the document container at `at`:
        !! the placeholders' text from the slide list, the other text boxes
        !! from each slide's drawing.
        integer(int8), intent(in) :: pd(:)
        integer, intent(in) :: at, offsets(:)
        integer, intent(inout) :: sx, sy
        type(slide_t), allocatable, intent(out) :: slides(:)
        integer :: p, end_, typ, ln, q, qend, kind, n, k
        type(slide_t), allocatable :: grown(:)
        type(box_t) :: box
        allocate (slides(0))
        n = 0
        kind = 4
        p = at + 8
        end_ = at + 8 + lei32(pd, at + 4)
        do while (p + 8 <= end_)
            typ = le16(pd, p + 2)
            ln = lei32(pd, p + 4)
            if (typ == RT_DOCUMENT_ATOM) then
                sx = lei32(pd, p + 8)
                sy = lei32(pd, p + 12)
            else if (typ == RT_SLWT .and. ishft(le16(pd, p), -4) == 0) then
                q = p + 8
                qend = p + 8 + ln
                do while (q + 8 <= qend)
                    select case (le16(pd, q + 2))
                    case (RT_SLIDE_PERSIST)
                        allocate (grown(n + 1))
                        grown(1:n) = slides
                        call move_alloc(grown, slides)
                        n = n + 1
                        allocate (slides(n)%boxes(0))
                        slides(n)%persist = lei32(pd, q + 8)
                    case (RT_TEXT_HEADER)
                        kind = lei32(pd, q + 8)
                    case (RT_TEXT_CHARS, RT_TEXT_BYTES)
                        if (n > 0) then
                            box = box_t()
                            box%kind = kind
                            box%text = atom_text(pd, q)
                            slides(n)%boxes = [slides(n)%boxes, box]
                        end if
                    end select
                    q = q + 8 + lei32(pd, q + 4)
                end do
            end if
            p = p + 8 + ln
        end do
        ! the text boxes of the slides' drawings that are not placeholders
        do k = 1, n
            if (slides(k)%persist < 1 .or. slides(k)%persist > size(offsets)) cycle
            q = offsets(slides(k)%persist)
            if (q < 0 .or. q + 8 > size(pd)) cycle
            if (le16(pd, q + 2) /= RT_SLIDE) cycle
            call drawing_boxes(pd, q + 8, q + 8 + lei32(pd, q + 4), slides(k))
        end do
    end subroutine read_document

    recursive subroutine drawing_boxes(pd, lo, hi, s)
        !! The text boxes in records lo..hi: each shape container's anchor
        !! and the text of its client text box.
        integer(int8), intent(in) :: pd(:)
        integer, intent(in) :: lo, hi
        type(slide_t), intent(inout) :: s
        integer :: p, typ, ln, ver, q, kind
        type(box_t) :: box
        logical :: has_text
        p = lo
        do while (p + 8 <= hi)
            ver = iand(le16(pd, p), 15)
            typ = le16(pd, p + 2)
            ln = lei32(pd, p + 4)
            if (ln < 0) exit
            if (typ == RT_SP_CONTAINER) then
                box = box_t()
                has_text = .false.
                kind = 4
                q = p + 8
                do while (q + 8 <= p + 8 + ln)
                    select case (le16(pd, q + 2))
                    case (RT_CLIENT_ANCHOR)
                        if (lei32(pd, q + 4) == 8) then
                            box%y = s16(le16(pd, q + 8))
                            box%x = s16(le16(pd, q + 10))
                            box%w = s16(le16(pd, q + 12)) - box%x
                            box%h = s16(le16(pd, q + 14)) - box%y
                        else
                            box%y = lei32(pd, q + 8)
                            box%x = lei32(pd, q + 12)
                            box%w = lei32(pd, q + 16) - box%x
                            box%h = lei32(pd, q + 20) - box%y
                        end if
                    case (RT_CLIENT_TEXTBOX)
                        call textbox(q + 8, q + 8 + lei32(pd, q + 4))
                    end select
                    q = q + 8 + lei32(pd, q + 4)
                end do
                if (has_text) s%boxes = [s%boxes, box]
            else if (ver == 15) then
                call drawing_boxes(pd, p + 8, p + 8 + ln, s)
            end if
            p = p + 8 + ln
        end do
    contains
        subroutine textbox(a, b)
            integer, intent(in) :: a, b
            integer :: r
            r = a
            do while (r + 8 <= b)
                select case (le16(pd, r + 2))
                case (RT_TEXT_HEADER)
                    kind = lei32(pd, r + 8)
                case (RT_TEXT_CHARS, RT_TEXT_BYTES)
                    box%kind = kind
                    box%text = atom_text(pd, r)
                    has_text = .true.
                end select
                r = r + 8 + lei32(pd, r + 4)
            end do
        end subroutine textbox
    end subroutine drawing_boxes

    integer function s16(u)
        integer, intent(in) :: u
        s16 = u
        if (u >= 32768) s16 = u - 65536
    end function s16

    function atom_text(pd, at) result(s)
        !! The text of a TextCharsAtom (UTF-16) or TextBytesAtom (Latin-1) as
        !! code points joined in UTF-8, paragraphs split by CR.
        integer(int8), intent(in) :: pd(:)
        integer, intent(in) :: at
        character(len=:), allocatable :: s
        integer :: n, k, c
        type(builder_t) :: b
        n = lei32(pd, at + 4)
        if (le16(pd, at + 2) == RT_TEXT_CHARS) then
            do k = 0, n / 2 - 1
                c = le16(pd, at + 8 + 2 * k)
                if (c == 13 .or. c == 11) then
                    call b%add(achar(c))
                else
                    call b%add(xml_text(c))
                end if
            end do
        else
            do k = 0, n - 1
                c = iand(int(pd(at + 8 + k + 1)), 255)
                if (c == 13 .or. c == 11) then
                    call b%add(achar(c))
                else
                    call b%add(xml_text(cp1252(c)))
                end if
            end do
        end if
        s = b%str()
    end function atom_text

    subroutine package(slides, sx, sy, out)
        !! The parts of a presentation with the slides in master units.
        type(slide_t), intent(in) :: slides(:)
        integer, intent(in) :: sx, sy
        integer(int8), allocatable, intent(out) :: out(:)
        type(zip_writer_t) :: z
        type(builder_t) :: types, pres, rels
        character(*), parameter :: HEAD = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
        character(*), parameter :: NS = 'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main"'
        character(*), parameter :: REL = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = 'http://schemas.openxmlformats.org/package/2006/relationships'
        character(*), parameter :: TREE = '<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/>' // &
            '</p:nvGrpSpPr><p:grpSpPr/>'
        integer :: k
        call types%add(HEAD // '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Override PartName="/ppt/presentation.xml" ' // &
            'ContentType="application/vnd.openxmlformats-officedocument.presentationml.presentation.main+xml"/>' // &
            '<Override PartName="/ppt/slideMasters/slideMaster1.xml" ContentType="application/vnd.openxmlformats-' // &
            'officedocument.presentationml.slideMaster+xml"/><Override PartName="/ppt/slideLayouts/slideLayout1.' // &
            'xml" ContentType="application/vnd.openxmlformats-officedocument.presentationml.slideLayout+xml"/>' // &
            '<Override PartName="/ppt/theme/theme1.xml" ContentType="application/vnd.openxmlformats-' // &
            'officedocument.theme+xml"/>')
        call pres%add(HEAD // '<p:presentation ' // NS // '><p:sldMasterIdLst><p:sldMasterId id="2147483648" ' // &
            'r:id="rId1"/></p:sldMasterIdLst><p:sldIdLst>')
        call rels%add(HEAD // '<Relationships xmlns="' // PKG // '"><Relationship Id="rId1" Type="' // REL // &
            'slideMaster" Target="slideMasters/slideMaster1.xml"/><Relationship Id="rId2" Type="' // REL // &
            'theme" Target="theme/theme1.xml"/>')
        do k = 1, size(slides)
            call types%add('<Override PartName="/ppt/slides/slide' // itoa(k) // '.xml" ContentType="application/' // &
                'vnd.openxmlformats-officedocument.presentationml.slide+xml"/>')
            call pres%add('<p:sldId id="' // itoa(255 + k) // '" r:id="rId' // itoa(k + 2) // '"/>')
            call rels%add('<Relationship Id="rId' // itoa(k + 2) // '" Type="' // REL // 'slide" Target="slides/' // &
                'slide' // itoa(k) // '.xml"/>')
            call zip_add(z, "ppt/slides/slide" // itoa(k) // ".xml", str_to_bytes(HEAD // '<p:sld ' // NS // &
                '><p:cSld><p:spTree>' // TREE // shapes(slides(k)) // '</p:spTree></p:cSld></p:sld>'))
            call zip_add(z, "ppt/slides/_rels/slide" // itoa(k) // ".xml.rels", str_to_bytes(HEAD // &
                '<Relationships xmlns="' // PKG // '"><Relationship Id="rId1" Type="' // REL // 'slideLayout" ' // &
                'Target="../slideLayouts/slideLayout1.xml"/></Relationships>'))
        end do
        call types%add('</Types>')
        call pres%add('</p:sldIdLst><p:sldSz cx="' // itoa(emu(sx)) // '" cy="' // itoa(emu(sy)) // '"/>' // &
            '<p:notesSz cx="6858000" cy="9144000"/></p:presentation>')
        call rels%add('</Relationships>')
        call zip_add(z, "[Content_Types].xml", str_to_bytes(types%str()))
        call zip_add(z, "_rels/.rels", str_to_bytes(HEAD // '<Relationships xmlns="' // PKG // '"><Relationship ' // &
            'Id="rId1" Type="' // REL // 'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes(pres%str()))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(rels%str()))
        call zip_add(z, "ppt/slideMasters/slideMaster1.xml", str_to_bytes(HEAD // '<p:sldMaster ' // NS // &
            '><p:cSld><p:spTree>' // TREE // '</p:spTree></p:cSld><p:clrMap bg1="lt1" tx1="dk1" bg2="lt2" ' // &
            'tx2="dk2" accent1="accent1" accent2="accent2" accent3="accent3" accent4="accent4" accent5="accent5" ' // &
            'accent6="accent6" hlink="hlink" folHlink="folHlink"/><p:sldLayoutIdLst><p:sldLayoutId ' // &
            'id="2147483649" r:id="rId1"/></p:sldLayoutIdLst></p:sldMaster>'))
        call zip_add(z, "ppt/slideMasters/_rels/slideMaster1.xml.rels", str_to_bytes(HEAD // '<Relationships ' // &
            'xmlns="' // PKG // '"><Relationship Id="rId1" Type="' // REL // 'slideLayout" Target="../slideLayouts/' // &
            'slideLayout1.xml"/><Relationship Id="rId2" Type="' // REL // 'theme" Target="../theme/theme1.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "ppt/slideLayouts/slideLayout1.xml", str_to_bytes(HEAD // '<p:sldLayout ' // NS // &
            ' type="blank"><p:cSld name="Blank"><p:spTree>' // TREE // '</p:spTree></p:cSld></p:sldLayout>'))
        call zip_add(z, "ppt/slideLayouts/_rels/slideLayout1.xml.rels", str_to_bytes(HEAD // '<Relationships ' // &
            'xmlns="' // PKG // '"><Relationship Id="rId1" Type="' // REL // 'slideMaster" Target="../slideMasters/' // &
            'slideMaster1.xml"/></Relationships>'))
        call zip_add(z, "ppt/theme/theme1.xml", str_to_bytes(HEAD // theme()))
        call zip_finish(z, out)
    contains
        integer function emu(units)
            !! Master units (576 an inch) in EMU (914400 an inch).
            integer, intent(in) :: units
            emu = nint(real(units, 8) * 1587.5d0)
        end function emu

        function shapes(s) result(xml)
            !! A slide's text boxes: placed where the file says, else a title
            !! across the top and the body below it.
            type(slide_t), intent(in) :: s
            character(len=:), allocatable :: xml
            integer :: j, x, y, w, h, size_
            logical :: title, bullets
            xml = ""
            do j = 1, size(s%boxes)
                associate (b => s%boxes(j))
                    title = b%kind == 0 .or. b%kind == 6
                    bullets = b%kind == 1 .or. b%kind == 7 .or. b%kind == 8
                    if (b%w > 0 .and. b%h > 0) then
                        x = b%x
                        y = b%y
                        w = b%w
                        h = b%h
                    else if (title) then
                        x = sx / 12
                        y = sy / 16
                        w = sx - sx / 6
                        h = sy / 6
                    else
                        x = sx / 12
                        y = sy / 4
                        w = sx - sx / 6
                        h = sy - sy / 4 - sy / 12
                    end if
                    size_ = merge(4000, merge(2400, 1800, bullets .or. b%kind == 5), title)
                    if (b%kind == 6) size_ = 4400
                    xml = xml // '<p:sp><p:nvSpPr><p:cNvPr id="' // itoa(j + 1) // '" name="Text ' // itoa(j) // &
                        '"/><p:cNvSpPr txBox="1"/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="' // itoa(emu(x)) // &
                        '" y="' // itoa(emu(y)) // '"/><a:ext cx="' // itoa(emu(w)) // '" cy="' // itoa(emu(h)) // &
                        '"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:noFill/></p:spPr>' // &
                        '<p:txBody><a:bodyPr wrap="square" anchor="' // trim(merge("ctr", "t  ", title)) // &
                        '"><a:normAutofit/></a:bodyPr><a:lstStyle/>' // paragraphs(b%text, size_, bullets, &
                        b%kind == 5 .or. b%kind == 6) // '</p:txBody></p:sp>'
                end associate
            end do
        end function shapes

        function paragraphs(text, size_, bullets, centred) result(xml)
            character(*), intent(in) :: text
            integer, intent(in) :: size_
            logical, intent(in) :: bullets, centred
            character(len=:), allocatable :: xml, line, ppr
            integer :: a, b
            xml = ""
            ppr = ""
            if (bullets) ppr = '<a:pPr marL="342900" indent="-342900"><a:buFont typeface="Arial"/>' // &
                '<a:buChar char="&#8226;"/></a:pPr>'
            if (centred) ppr = '<a:pPr algn="ctr"/>'
            a = 1
            do
                b = scan(text(a:), achar(13))
                if (b == 0) then
                    line = text(a:)
                else
                    line = text(a:a + b - 2)
                end if
                xml = xml // '<a:p>' // ppr // '<a:r><a:rPr lang="en-US" sz="' // itoa(size_) // '" dirty="0"/>' // &
                    '<a:t>' // breaks(line) // '</a:t></a:r></a:p>'
                if (b == 0) exit
                a = a + b
            end do
        end function paragraphs

        function breaks(line) result(t)
            !! A vertical tab (a line break in the paragraph) as a space.
            character(*), intent(in) :: line
            character(len=:), allocatable :: t
            integer :: q
            t = line
            do q = 1, len(t)
                if (t(q:q) == achar(11)) t(q:q) = " "
            end do
        end function breaks
    end subroutine package

    function theme() result(xml)
        !! An Office theme: its colours and the Calibri fonts.
        character(len=:), allocatable :: xml
        character(*), parameter :: FILL = '<a:solidFill><a:schemeClr val="phClr"/></a:solidFill>'
        character(*), parameter :: LINE = '<a:ln w="9525"><a:solidFill><a:schemeClr val="phClr"/></a:solidFill></a:ln>'
        xml = '<a:theme xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" name="Office Theme">' // &
            '<a:themeElements><a:clrScheme name="Office"><a:dk1><a:sysClr val="windowText" lastClr="000000"/>' // &
            '</a:dk1><a:lt1><a:sysClr val="window" lastClr="FFFFFF"/></a:lt1><a:dk2><a:srgbClr val="44546A"/>' // &
            '</a:dk2><a:lt2><a:srgbClr val="E7E6E6"/></a:lt2><a:accent1><a:srgbClr val="4472C4"/></a:accent1>' // &
            '<a:accent2><a:srgbClr val="ED7D31"/></a:accent2><a:accent3><a:srgbClr val="A5A5A5"/></a:accent3>' // &
            '<a:accent4><a:srgbClr val="FFC000"/></a:accent4><a:accent5><a:srgbClr val="5B9BD5"/></a:accent5>' // &
            '<a:accent6><a:srgbClr val="70AD47"/></a:accent6><a:hlink><a:srgbClr val="0563C1"/></a:hlink>' // &
            '<a:folHlink><a:srgbClr val="954F72"/></a:folHlink></a:clrScheme><a:fontScheme name="Office">' // &
            '<a:majorFont><a:latin typeface="Calibri Light"/><a:ea typeface=""/><a:cs typeface=""/></a:majorFont>' // &
            '<a:minorFont><a:latin typeface="Calibri"/><a:ea typeface=""/><a:cs typeface=""/></a:minorFont>' // &
            '</a:fontScheme><a:fmtScheme name="Office"><a:fillStyleLst>' // FILL // FILL // FILL // &
            '</a:fillStyleLst><a:lnStyleLst>' // LINE // LINE // LINE // '</a:lnStyleLst><a:effectStyleLst>' // &
            '<a:effectStyle><a:effectLst/></a:effectStyle><a:effectStyle><a:effectLst/></a:effectStyle>' // &
            '<a:effectStyle><a:effectLst/></a:effectStyle></a:effectStyleLst><a:bgFillStyleLst>' // FILL // FILL // &
            FILL // '</a:bgFillStyleLst></a:fmtScheme></a:themeElements></a:theme>'
    end function theme
end module msb_ppt
