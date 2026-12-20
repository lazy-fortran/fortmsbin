# fortmsbin

Office 97-2003 binary files in Fortran: Word documents (`.doc`), Excel
workbooks (`.xls`) and PowerPoint presentations (`.ppt`) read from their
compound files and turned into Office Open XML (`.docx`, `.xlsx`, `.pptx`), so
that an application that edits those can open the old files too.

```fortran
use fortmsbin, only: doc_to_docx, xls_to_xlsx, ppt_to_pptx, cfb_is
call doc_to_docx(bytes, docx, st)
```

| Format | Kept |
|---|---|
| `.doc` | the main text, bold, italic, underline, strike, size, colour and font of runs on top of their style, alignment, indents and spacing of paragraphs, headings and title, tables with their cell widths, field results, page size and margins |
| `.xls` | sheets, numbers, texts, booleans, errors, formulas (shared ones included, common functions) with their last results, column widths |
| `.ppt` | slides in order at the deck's size, titles, bullet points and other text boxes where they stand |

Not read yet: pictures, headers and footers, footnotes, lists' numbering,
cell formats and charts, slide masters and drawings, and encrypted files.

The command `fortmsbin IN OUT` converts one file. Word, Excel and PowerPoint
open the converted test files. Built with [fpm](https://fpm.fortran-lang.org/):
`fpm test`. The test files in
`test/data` were written by Word, Excel and PowerPoint from the text in the
tests.
