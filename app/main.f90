program fortmsbin_convert
    !! fortmsbin IN OUT: an Office 97-2003 file (.doc, .xls, .ppt) written as
    !! Office Open XML (.docx, .xlsx, .pptx).
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, read_file, write_file
    use fortmsbin, only: doc_to_docx, xls_to_xlsx, ppt_to_pptx
    implicit none
    character(len=4096) :: a, b
    integer(int8), allocatable :: bytes(:), out(:)
    type(status_t) :: st
    integer :: n
    if (command_argument_count() /= 2) then
        print '(a)', "usage: fortmsbin IN.doc|IN.xls|IN.ppt OUT"
        stop 2
    end if
    call get_command_argument(1, a)
    call get_command_argument(2, b)
    call read_file(trim(a), bytes, st)
    if (st%ok()) then
        n = len_trim(a)
        select case (a(max(1, n - 3):n))
        case (".doc", ".DOC"); call doc_to_docx(bytes, out, st)
        case (".xls", ".XLS"); call xls_to_xlsx(bytes, out, st)
        case default; call ppt_to_pptx(bytes, out, st)
        end select
    end if
    if (st%ok()) call write_file(trim(b), out, st)
    if (.not. st%ok()) then
        print '(a)', st%message
        error stop 1
    end if
end program fortmsbin_convert
