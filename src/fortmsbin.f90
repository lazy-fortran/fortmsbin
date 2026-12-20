module fortmsbin
    !! Office 97-2003 binary files read and turned into Office Open XML.
    use msb_cfb, only: cfb_is
    use msb_doc, only: doc_to_docx
    use msb_xls, only: xls_to_xlsx
    use msb_ppt, only: ppt_to_pptx
    implicit none
    private
    public :: cfb_is, doc_to_docx, xls_to_xlsx, ppt_to_pptx
end module fortmsbin
