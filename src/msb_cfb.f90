module msb_cfb
    !! Compound files ([MS-CFB]): the sector chains of the file allocation
    !! table and of the mini stream, the directory, and a stream by its name.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT
    implicit none
    private

    public :: cfb_t, cfb_open, cfb_stream, cfb_is, le16, le32, lei32

    integer, parameter :: FREESECT = -1, ENDOFCHAIN = -2

    type :: entry_t
        character(len=:), allocatable :: name
        integer :: kind = 0          ! 1 storage, 2 stream, 5 root
        integer :: start = 0
        integer(int64) :: size = 0
    end type entry_t

    type :: cfb_t
        integer(int8), allocatable :: bytes(:)
        integer :: sector = 512, mini = 64
        integer(int64) :: cutoff = 4096
        integer, allocatable :: fat(:), minifat(:)
        type(entry_t), allocatable :: entries(:)
        integer(int8), allocatable :: ministream(:)
    end type cfb_t

contains

    logical function cfb_is(bytes)
        !! Whether the bytes start with a compound file's signature.
        integer(int8), intent(in) :: bytes(:)
        integer(int8), parameter :: SIG(8) = int([208, 207, 17, 224, 161, 177, 26, 225] - &
            256 * merge(1, 0, [208, 207, 17, 224, 161, 177, 26, 225] > 127), int8)
        cfb_is = size(bytes) >= 512
        if (cfb_is) cfb_is = all(bytes(1:8) == SIG)
    end function cfb_is

    integer function le16(b, at) result(v)
        !! The unsigned 16-bit little-endian value at byte offset `at` (0-based).
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        v = 0
        if (at < 0 .or. at + 2 > size(b)) return
        v = iand(int(b(at + 1)), 255) + 256 * iand(int(b(at + 2)), 255)
    end function le16

    integer(int64) function le32(b, at) result(v)
        !! The unsigned 32-bit little-endian value at byte offset `at`.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        integer :: k
        v = 0
        if (at < 0 .or. at + 4 > size(b)) return
        do k = 3, 0, -1
            v = v * 256 + iand(int(b(at + 1 + k), int64), 255_int64)
        end do
    end function le32

    integer function lei32(b, at) result(v)
        !! The signed 32-bit little-endian value at byte offset `at`.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        integer(int64) :: u
        u = le32(b, at)
        if (u >= 2_int64**31) u = u - 2_int64**32
        v = int(u)
    end function lei32

    subroutine cfb_open(bytes, f, st)
        !! The compound file in `bytes`: its allocation tables and directory.
        integer(int8), intent(in) :: bytes(:)
        type(cfb_t), intent(out) :: f
        type(status_t), intent(out) :: st
        integer :: shift, n_fat, first_dir, first_minifat, n_minifat, first_difat, n_difat
        integer :: k, j, s, n, per, at
        integer, allocatable :: fat_sectors(:), chain(:)
        integer(int8), allocatable :: dir(:), mf(:)
        st = status_t()
        if (.not. cfb_is(bytes)) then
            st = status_fail(STD_ERR_FORMAT, "not a compound file")
            return
        end if
        f%bytes = bytes
        shift = le16(bytes, 30)
        f%sector = 2**shift
        f%mini = 2**le16(bytes, 32)
        n_fat = int(le32(bytes, 44))
        first_dir = lei32(bytes, 48)
        f%cutoff = le32(bytes, 56)
        first_minifat = lei32(bytes, 60)
        n_minifat = int(le32(bytes, 64))
        first_difat = lei32(bytes, 68)
        n_difat = int(le32(bytes, 72))
        ! the sectors of the allocation table: 109 in the header, the rest in
        ! the DIFAT chain
        allocate (fat_sectors(n_fat))
        n = 0
        do k = 0, 108
            if (n >= n_fat) exit
            n = n + 1
            fat_sectors(n) = lei32(bytes, 76 + 4 * k)
        end do
        s = first_difat
        per = f%sector / 4 - 1
        do j = 1, n_difat
            if (s < 0) exit
            at = offset(f, s)
            do k = 0, per - 1
                if (n >= n_fat) exit
                n = n + 1
                fat_sectors(n) = lei32(bytes, at + 4 * k)
            end do
            s = lei32(bytes, at + 4 * per)
        end do
        allocate (f%fat(n_fat * f%sector / 4))
        f%fat = FREESECT
        do j = 1, n_fat
            at = offset(f, fat_sectors(j))
            do k = 0, f%sector / 4 - 1
                f%fat((j - 1) * (f%sector / 4) + k + 1) = lei32(bytes, at + 4 * k)
            end do
        end do
        ! the directory
        call read_chain(f, first_dir, -1_int64, dir)
        n = size(dir) / 128
        allocate (f%entries(n))
        do k = 0, n - 1
            call read_entry(dir(128 * k + 1:128 * k + 128), f%entries(k + 1))
        end do
        ! the mini stream (the root entry's data) and its allocation table
        if (n_minifat > 0 .and. first_minifat >= 0) then
            call read_chain(f, first_minifat, -1_int64, mf)
            allocate (f%minifat(size(mf) / 4))
            do k = 0, size(f%minifat) - 1
                f%minifat(k + 1) = lei32(mf, 4 * k)
            end do
        else
            allocate (f%minifat(0))
        end if
        if (n > 0) then
            call read_chain(f, f%entries(1)%start, f%entries(1)%size, f%ministream)
        else
            allocate (f%ministream(0))
        end if
        if (allocated(chain)) deallocate (chain)
    end subroutine cfb_open

    integer function offset(f, s) result(at)
        !! The byte offset of sector s (after the header sector).
        type(cfb_t), intent(in) :: f
        integer, intent(in) :: s
        at = (s + 1) * f%sector
    end function offset

    subroutine read_chain(f, first, length, out)
        !! The sectors of the chain from `first`, cut to `length` bytes (-1 all).
        type(cfb_t), intent(in) :: f
        integer, intent(in) :: first
        integer(int64), intent(in) :: length
        integer(int8), allocatable, intent(out) :: out(:)
        integer :: s, n, at, guard
        integer(int8), allocatable :: grown(:)
        allocate (out(0))
        s = first
        n = 0
        guard = 0
        do while (s >= 0 .and. guard <= size(f%fat))
            guard = guard + 1
            at = offset(f, s)
            if (at + f%sector > size(f%bytes)) exit
            allocate (grown(n + f%sector))
            grown(1:n) = out(1:n)
            grown(n + 1:n + f%sector) = f%bytes(at + 1:at + f%sector)
            call move_alloc(grown, out)
            n = n + f%sector
            if (s + 1 > size(f%fat)) exit
            s = f%fat(s + 1)
        end do
        if (length >= 0 .and. length < n) out = out(1:length)
    end subroutine read_chain

    subroutine read_entry(b, e)
        integer(int8), intent(in) :: b(:)
        type(entry_t), intent(out) :: e
        integer :: n, k, c
        character(len=64) :: name
        n = max(0, le16(b, 64) / 2 - 1)
        name = ""
        do k = 1, min(n, 32)
            c = le16(b, 2 * (k - 1))
            if (c < 128) then
                name(k:k) = achar(c)
            else
                name(k:k) = "?"
            end if
        end do
        e%name = trim(name)
        e%kind = iand(int(b(67)), 255)
        e%start = lei32(b, 116)
        e%size = le32(b, 120)
    end subroutine read_entry

    subroutine cfb_stream(f, name, out, st)
        !! The stream named `name` (any storage), its bytes in `out`.
        type(cfb_t), intent(in) :: f
        character(*), intent(in) :: name
        integer(int8), allocatable, intent(out) :: out(:)
        type(status_t), intent(out) :: st
        integer :: k, s, n, guard, at
        st = status_t()
        do k = 2, size(f%entries)
            if (f%entries(k)%kind /= 2 .or. f%entries(k)%name /= name) cycle
            if (f%entries(k)%size >= f%cutoff) then
                call read_chain(f, f%entries(k)%start, f%entries(k)%size, out)
            else
                ! in the mini stream, in mini sectors
                allocate (out(f%entries(k)%size))
                s = f%entries(k)%start
                n = 0
                guard = 0
                do while (s >= 0 .and. n < f%entries(k)%size .and. guard <= size(f%minifat))
                    guard = guard + 1
                    at = s * f%mini
                    if (at + f%mini > size(f%ministream)) exit
                    out(n + 1:min(n + f%mini, int(f%entries(k)%size))) = &
                        f%ministream(at + 1:at + min(f%mini, int(f%entries(k)%size) - n))
                    n = n + f%mini
                    if (s + 1 > size(f%minifat)) exit
                    s = f%minifat(s + 1)
                end do
            end if
            return
        end do
        allocate (out(0))
        st = status_fail(STD_ERR_FORMAT, "no stream " // name)
    end subroutine cfb_stream
end module msb_cfb
