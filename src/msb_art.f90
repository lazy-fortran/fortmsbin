module msb_art
    !! OfficeArt (the drawings of Word, Excel and PowerPoint 97-2003): the
    !! pictures (BLIPs) among its records.
    use iso_fortran_env, only: int8
    use msb_cfb, only: le16, lei32
    implicit none
    private

    public :: find_blip

contains

    recursive subroutine find_blip(b, lo, hi, img, ext)
        !! The first picture (PNG, JPEG or device-independent bitmap) among
        !! the OfficeArt records from byte lo to hi.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: lo, hi
        integer(int8), allocatable, intent(out) :: img(:)
        character(len=:), allocatable, intent(out) :: ext
        integer :: p, ver, inst, typ, ln, uids, skip
        integer(int8), allocatable :: inner(:)
        character(len=:), allocatable :: e2
        p = lo
        do while (p + 8 <= hi)
            ver = iand(le16(b, p), 15)
            inst = ishft(le16(b, p), -4)
            typ = le16(b, p + 2)
            ln = lei32(b, p + 4)
            if (ln < 0 .or. p + 8 + ln > size(b)) exit
            select case (typ)
            case (int(z'F01E'), int(z'F01D'), int(z'F01F'), int(z'F02A'))
                uids = 1
                if (any(inst == [int(z'6E1'), int(z'46B'), int(z'6E3'), int(z'7A9'), int(z'6E5')])) uids = 2
                skip = 16 * uids + 1
                if (ln <= skip) exit
                img = b(p + 8 + skip + 1:p + 8 + ln)
                select case (typ)
                case (int(z'F01E')); ext = "png"
                case (int(z'F01F'))
                    ! a bitmap without its file header: given one
                    ext = "bmp"
                    img = [bmp_header(size(img), img), img]
                case default; ext = "jpeg"
                end select
                return
            case (int(z'F007'))
                ! a BSE: its BLIP after 36 bytes and the name
                call find_blip(b, p + 8 + 36 + iand(int(b(p + 8 + 33 + 1)), 255), p + 8 + ln, inner, e2)
                if (allocated(inner)) then
                    img = inner
                    ext = e2
                    return
                end if
            case default
                if (ver == 15) then
                    call find_blip(b, p + 8, p + 8 + ln, inner, e2)
                    if (allocated(inner)) then
                        img = inner
                        ext = e2
                        return
                    end if
                end if
            end select
            p = p + 8 + ln
        end do
    end subroutine find_blip

    function bmp_header(n, dib) result(h)
        !! A BITMAPFILEHEADER before a DIB of n bytes: its size and where
        !! the pixels begin.
        integer, intent(in) :: n
        integer(int8), intent(in) :: dib(:)
        integer(int8) :: h(14)
        integer :: total, offset, hs, bits, colours
        total = n + 14
        hs = lei32(dib, 0)
        bits = le16(dib, 14)
        colours = lei32(dib, 32)
        if (colours == 0 .and. bits <= 8) colours = 2**bits
        offset = 14 + hs + 4 * colours
        h = 0
        h(1) = int(iachar("B"), int8)
        h(2) = int(iachar("M"), int8)
        h(3:6) = transfer(total, h(3:6))
        h(11:14) = transfer(offset, h(11:14))
    end function bmp_header
end module msb_art
