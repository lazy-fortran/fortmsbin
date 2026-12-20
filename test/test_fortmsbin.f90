program test_fortmsbin
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, read_file
    use msb_cfb
    use fortmsbin, only: doc_to_docx, xls_to_xlsx, ppt_to_pptx
    use fortzip, only: zip_archive_t, zip_open, zip_read
    use fortstd, only: bytes_to_str
    implicit none
    integer :: failures = 0
    call check_cfb()
    call check_doc()
    call check_xls()
    call check_ppt()
    call check_pictures_lists()
    if (failures > 0) error stop 1
    print '(a)', "fortmsbin: all checks passed"
contains
    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            failures = failures + 1
            print '(a)', "FAIL: " // what
        end if
    end subroutine check

    subroutine check_cfb()
        !! The streams of the three test files Word, Excel and PowerPoint wrote.
        integer(int8), allocatable :: b(:), s(:)
        type(status_t) :: st
        type(cfb_t) :: f
        call read_file("test/data/legacy.doc", b, st)
        call cfb_open(b, f, st)
        call check(st%ok(), "the Word file is a compound file")
        call cfb_stream(f, "WordDocument", s, st)
        call check(st%ok() .and. le16(s, 0) == 42476, "its WordDocument stream begins with the FIB's magic A5EC")
        call read_file("test/data/legacy.xls", b, st)
        call cfb_open(b, f, st)
        call cfb_stream(f, "Workbook", s, st)
        call check(st%ok() .and. le16(s, 0) == 2057, "the Excel file's Workbook stream begins with BOF (0809)")
        call read_file("test/data/legacy.ppt", b, st)
        call cfb_open(b, f, st)
        call cfb_stream(f, "PowerPoint Document", s, st)
        call check(st%ok() .and. size(s) > 100, "the PowerPoint file's document stream")
    end subroutine check_cfb

    function part(pkg, name) result(text)
        !! Part `name` of the package in `pkg` as text ("" when absent).
        integer(int8), intent(in) :: pkg(:)
        character(*), intent(in) :: name
        character(len=:), allocatable :: text
        type(zip_archive_t) :: arc
        integer(int8), allocatable :: data(:)
        integer :: k, status
        text = ""
        call zip_open(pkg, arc, status)
        if (status /= 0) return
        do k = 1, size(arc%entries)
            if (arc%entries(k)%name /= name) cycle
            call zip_read(arc, k, data, status)
            if (status == 0) text = bytes_to_str(data)
        end do
    end function part

    subroutine check_doc()
        !! The Word 97-2003 test file as a Word document: its text, bold and
        !! italic words, 16 pt, umlauts and the euro sign, the title's style,
        !! a table of 2 by 2 cells and the paragraph after it.
        integer(int8), allocatable :: b(:), out(:)
        type(status_t) :: st
        character(len=:), allocatable :: x
        call read_file("test/data/legacy.doc", b, st)
        call doc_to_docx(b, out, st)
        call check(st%ok(), "the Word 97-2003 file converts")
        if (.not. st%ok()) print '(a)', st%message
        if (.not. st%ok()) return
        x = part(out, "word/document.xml")
        call check(index(x, "Legacy test document") > 0, "the title's text")
        call check(index(x, '<w:pStyle w:val="Title"/>') > 0 .and. index(x, '<w:pStyle w:val="Heading1"/>') > 0, &
            "the title's and the heading's styles")
        call check(index(part(out, "word/styles.xml"), 'w:ascii="Aptos"') > 0, "the text's default font")
        call check(index(x, "<w:b/>") > 0 .and. index(x, "<w:i/>") > 0, "bold and italic")
        call check(index(x, '<w:sz w:val="32"/>') > 0, "16 pt as 32 half points")
        call check(index(x, "Grüße aus Österreich") > 0 .and. index(x, "€") > 0, "umlauts and the euro sign")
        call check(count_of(x, "<w:tr>") == 2 .and. count_of(x, "<w:tc>") == 4, "a table of 2 by 2 cells")
        call check(index(x, ">A1<") > 0 .and. index(x, ">B2<") > 0, "the cells' text")
        call check(index(x, "After the table.") > index(x, "</w:tbl>"), "the paragraph after the table")
    end subroutine check_doc

    subroutine check_xls()
        !! The Excel 97-2003 test file as an Excel workbook: its two sheets,
        !! texts, numbers, a boolean and two formulas with their results.
        integer(int8), allocatable :: b(:), out(:)
        type(status_t) :: st
        character(len=:), allocatable :: x, w
        call read_file("test/data/legacy.xls", b, st)
        call xls_to_xlsx(b, out, st)
        call check(st%ok(), "the Excel 97-2003 file converts")
        if (.not. st%ok()) print '(a)', st%message
        if (.not. st%ok()) return
        w = part(out, "xl/workbook.xml")
        call check(index(w, 'name="Budget"') > 0 .and. index(w, 'name="Notes"') > 0, "the sheets' names")
        x = part(out, "xl/worksheets/sheet1.xml")
        call check(index(x, '<c r="A1" t="inlineStr"><is><t xml:space="preserve">Item</t>') > 0, "a text")
        call check(index(x, '<c r="B2"><v>1200</v>') > 0 .and. index(x, '<c r="B3"><v>2.5</v>') > 0, "numbers")
        call check(index(x, "Grüße") > 0, "umlauts")
        call check(index(x, '<c r="B4"><f>SUM(B2:B3)</f><v>1202.5</v>') > 0, "a sum with its result")
        call check(index(x, '<c r="C2"><f>B2*2+1</f><v>2401</v>') > 0, "arithmetic with its result")
        call check(index(x, '<c r="A5" t="b"><v>1</v>') > 0, "a boolean")
        call check(index(part(out, "xl/worksheets/sheet2.xml"), "second sheet") > 0, "the second sheet")
    end subroutine check_xls

    subroutine check_ppt()
        !! The PowerPoint 97-2003 test file as a presentation: two slides at
        !! 13.333 by 7.5 inches, their titles, subtitle and bullet points.
        integer(int8), allocatable :: b(:), out(:)
        type(status_t) :: st
        character(len=:), allocatable :: s1, s2
        call read_file("test/data/legacy.ppt", b, st)
        call ppt_to_pptx(b, out, st)
        call check(st%ok(), "the PowerPoint 97-2003 file converts")
        if (.not. st%ok()) print '(a)', st%message
        if (.not. st%ok()) return
        call check(index(part(out, "ppt/presentation.xml"), '<p:sldSz cx="12192000" cy="6858000"/>') > 0, &
            "the slide size")
        s1 = part(out, "ppt/slides/slide1.xml")
        s2 = part(out, "ppt/slides/slide2.xml")
        call check(index(s1, ">Legacy deck<") > 0 .and. index(s1, ">Subtitle here<") > 0, "the first slide's text")
        call check(index(s2, ">Second slide<") > 0 .and. index(s2, ">First point<") > 0 .and. &
            index(s2, ">Second point with Grüße<") > 0, "the second slide's points")
        call check(count_of(s2, "<a:buChar") == 2, "two bullet points")
    end subroutine check_ppt

    subroutine check_pictures_lists()
        !! Word's and PowerPoint's test files with a picture (200 by 120 px):
        !! in the document an inline PNG at 150 by 90 pt, a bulleted list in
        !! Symbol's bullet and a numbered one; on the slide a picture shape
        !! at 300 by 180 pt and the title where its placeholder stands.
        integer(int8), allocatable :: b(:), out(:)
        type(status_t) :: st
        character(len=:), allocatable :: x, n, s1
        call read_file("test/data/pictures.doc", b, st)
        call doc_to_docx(b, out, st)
        call check(st%ok(), "the Word file with a picture converts")
        if (.not. st%ok()) return
        x = part(out, "word/document.xml")
        call check(index(x, '<wp:extent cx="1905000" cy="1143000"/>') > 0, "the picture at 150 by 90 pt")
        call check(len(part(out, "word/media/image1.png")) > 100, "its PNG in the package")
        call check(count_of(x, "<w:numPr>") == 4, "four list paragraphs")
        n = part(out, "word/numbering.xml")
        call check(index(n, '<w:numFmt w:val="bullet"/><w:lvlText w:val="&#61623;"/>') > 0 .and. &
            index(n, '<w:numFmt w:val="decimal"/><w:lvlText w:val="%1."/>') > 0, "a bulleted and a numbered list")
        call read_file("test/data/pictures.ppt", b, st)
        call ppt_to_pptx(b, out, st)
        call check(st%ok(), "the PowerPoint file with a picture converts")
        if (.not. st%ok()) return
        s1 = part(out, "ppt/slides/slide1.xml")
        call check(index(s1, '<a:off x="1270000" y="1905000"/><a:ext cx="3810000" cy="2286000"/>') > 0, &
            "the picture at (100, 150) pt, 300 by 180 pt")
        call check(len(part(out, "ppt/media/image1.png")) > 100, "its PNG in the deck")
        call check(index(part(out, "ppt/slides/_rels/slide1.xml.rels"), 'Target="../media/image1.png"') > 0, &
            "the slide's relationship to it")
    end subroutine check_pictures_lists

    integer function count_of(s, what) result(n)
        character(*), intent(in) :: s, what
        integer :: k, at
        n = 0
        at = 1
        do
            k = index(s(at:), what)
            if (k == 0) exit
            n = n + 1
            at = at + k + len(what) - 1
        end do
    end function count_of
end program test_fortmsbin
