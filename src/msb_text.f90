module msb_text
    !! Text helpers of the binary formats: Windows-1252 and UTF-16 code
    !! units as UTF-8, XML escapes and numbers as text.
    use iso_fortran_env, only: int8
    use fortstd, only: utf8_encode
    implicit none
    private

    public :: cp1252, utf16_at, xml_text, itoa, real_text

    ! Windows-1252's characters at 0x80..0x9F (0: unassigned)
    integer, parameter :: HIGH(0:31) = [8364, 0, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 352, 8249, 338, &
        0, 381, 0, 0, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 732, 8482, 353, 8250, 339, 0, 382, 376]

contains

    integer function cp1252(b) result(cp)
        !! The code point of Windows-1252 byte b.
        integer, intent(in) :: b
        cp = iand(b, 255)
        if (cp >= 128 .and. cp < 160) then
            cp = HIGH(cp - 128)
            if (cp == 0) cp = 63
        end if
    end function cp1252

    integer function utf16_at(b, at, used) result(cp)
        !! The code point of the UTF-16LE unit(s) at byte offset `at` (a
        !! surrogate pair joined); `used` its bytes, 2 or 4.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        integer, intent(out) :: used
        integer :: lo
        used = 2
        cp = 63
        if (at + 2 > size(b)) return
        cp = iand(int(b(at + 1)), 255) + 256 * iand(int(b(at + 2)), 255)
        if (cp >= 55296 .and. cp < 56320 .and. at + 4 <= size(b)) then
            lo = iand(int(b(at + 3)), 255) + 256 * iand(int(b(at + 4)), 255)
            if (lo >= 56320 .and. lo < 57344) then
                cp = 65536 + (cp - 55296) * 1024 + (lo - 56320)
                used = 4
            end if
        end if
    end function utf16_at

    function xml_text(cp) result(s)
        !! Code point cp as UTF-8 for XML text and attributes.
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        select case (cp)
        case (38); s = "&amp;"
        case (60); s = "&lt;"
        case (62); s = "&gt;"
        case (34); s = "&quot;"
        case (0:8, 11, 12, 14:31, 65534, 65535, 55296:57343); s = ""
        case default; s = utf8_encode(cp)
        end select
    end function xml_text

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') n
        s = trim(b)
    end function itoa

    function real_text(v) result(s)
        !! A number as a spreadsheet writes it: the fewest digits (up to 17)
        !! that read back the same, in plain notation where it is short.
        real(8), intent(in) :: v
        character(len=:), allocatable :: s
        character(len=40) :: b
        real(8) :: back
        integer :: k, ios
        if (v == aint(v) .and. abs(v) < 1.0d15) then
            write (b, '(i0)') nint(v, 8)
            s = trim(b)
            return
        end if
        do k = 1, 17
            if (abs(v) >= 1.0d-4 .and. abs(v) < 1.0d15) then
                write (b, '(f0.' // itoa(k) // ')') v
            else
                write (b, '(es24.' // itoa(k) // 'e3)') v
            end if
            read (b, *, iostat=ios) back
            if (ios == 0 .and. back == v) exit
        end do
        s = trim(adjustl(b))
        if (s(1:1) == ".") s = "0" // s
        if (len(s) > 1) then
            if (s(1:2) == "-.") s = "-0" // s(2:)
        end if
    end function real_text
end module msb_text
