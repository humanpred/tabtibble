# Escape Typst/Pandoc-markdown-significant characters

Backslash-escapes every character that starts a construct of Typst
markup – `* _ # @ $ < > \ \` \[ \] / = - + ~ '
"`-- and a period that is next to another one or ends a word (the`...`of an ellipsis, and the`1.`of a numbered list), so that a text renders as the characters it is made of: a`//`does not start a comment that swallows the rest of a cell, a leading`-`is not a bullet,`-1.5\`
keeps its hyphen-minus, and quotes stay straight.

\[ \]: R:%20

## Usage

``` r
escape_typst(x)
```

## Arguments

- x:

  A character vector.

## Value

`x` with each special character backslash-escaped, and each line end
made a space.

## Details

Whitespace is the exception: Typst markup, like markdown, shows a run of
spaces as one space. A line end, with the spaces and line ends around
it, is written as one space as well, so that a blank line in a text is
not a paragraph break, which would end the bold text of a column header
or of a heading line in the middle (an "unclosed delimiter" to Typst).

The same escapes work where the text is embedded in the surrounding
Quarto/Pandoc markdown (captions) or handed to
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) /
[`tinytable::tt()`](https://vincentarelbundock.github.io/tinytable/man/tt.html),
whose output is itself parsed as markdown or Typst source respectively.
Verified against Quarto 1.9.37 + Typst 0.14.2 and Quarto 1.10.20 + Typst
0.15.1: `gt` and `flextable` already escape their own cell content on
the way to Typst, so this function is applied to captions always, and to
cell text only for the "markdown", "tinytable" and "typst" backends (see
[`render_backend_table()`](https://humanpred.github.io/tabtibble/reference/render_backend_table.md));
applying it to `gt`/`flextable` output would double-escape.
