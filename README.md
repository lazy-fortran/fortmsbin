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
| `.doc` | the main text, bold, italic, underline, strike, size, colour and font of runs on top of their style, alignment, indents and spacing of paragraphs, headings and title, bulleted and numbered lists, inline pictures, tables with their cell widths, field results, page size and margins |
| `.xls` | sheets, numbers, texts, booleans, errors, formulas (shared ones included, common functions) with their last results, column widths |
| `.ppt` | slides in order at the deck's size, titles and bullet points where their placeholders stand, other text boxes and pictures |

Not read yet: floating pictures in documents, headers and footers,
footnotes, cell formats and charts, slide masters, text sizes from the deck's
styles, other drawings, and encrypted files.

The command `fortmsbin IN OUT` converts one file. Word, Excel and PowerPoint
open the converted test files. Built with [fpm](https://fpm.fortran-lang.org/):
`fpm test`. The test files in
`test/data` were written by Word, Excel and PowerPoint from the text in the
tests.
