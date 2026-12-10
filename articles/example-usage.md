# Example Usage

``` r

library(tabtibble)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
```

The `tabtibble` package is typically used to create a list of tables for
reporting, often in `quarto` or `rmarkdown`.

A simple example is to create a list of tables with each number of
cylinders grouped together.

``` r

d_tab <-
  mtcars %>%
  tidyr::nest(table = !"cyl") %>%
  dplyr::mutate(
    caption = glue::glue("Cars with {cyl} cylinders")
  ) %>%
  new_tab_tibble()
```

Then, print it! By default (the `tabtibble.knitr.auto.asis` option,
`TRUE`), no `results='asis'` chunk option is needed – the same mechanism
pander uses for its `knitr.auto.asis` option, returning the rendered
markdown as
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
so knitr inserts it directly.

``` r

knit_print(d_tab)
```

|  mpg |  disp |  hp | drat |    wt |  qsec |  vs |  am | gear | carb |
|-----:|------:|----:|-----:|------:|------:|----:|----:|-----:|-----:|
| 21.0 | 160.0 | 110 | 3.90 | 2.620 | 16.46 |   0 |   1 |    4 |    4 |
| 21.0 | 160.0 | 110 | 3.90 | 2.875 | 17.02 |   0 |   1 |    4 |    4 |
| 21.4 | 258.0 | 110 | 3.08 | 3.215 | 19.44 |   1 |   0 |    3 |    1 |
| 18.1 | 225.0 | 105 | 2.76 | 3.460 | 20.22 |   1 |   0 |    3 |    1 |
| 19.2 | 167.6 | 123 | 3.92 | 3.440 | 18.30 |   1 |   0 |    4 |    4 |
| 17.8 | 167.6 | 123 | 3.92 | 3.440 | 18.90 |   1 |   0 |    4 |    4 |
| 19.7 | 145.0 | 175 | 3.62 | 2.770 | 15.50 |   0 |   1 |    5 |    6 |

Cars with 6 cylinders {.table}

|  mpg |  disp |  hp | drat |    wt |  qsec |  vs |  am | gear | carb |
|-----:|------:|----:|-----:|------:|------:|----:|----:|-----:|-----:|
| 22.8 | 108.0 |  93 | 3.85 | 2.320 | 18.61 |   1 |   1 |    4 |    1 |
| 24.4 | 146.7 |  62 | 3.69 | 3.190 | 20.00 |   1 |   0 |    4 |    2 |
| 22.8 | 140.8 |  95 | 3.92 | 3.150 | 22.90 |   1 |   0 |    4 |    2 |
| 32.4 |  78.7 |  66 | 4.08 | 2.200 | 19.47 |   1 |   1 |    4 |    1 |
| 30.4 |  75.7 |  52 | 4.93 | 1.615 | 18.52 |   1 |   1 |    4 |    2 |
| 33.9 |  71.1 |  65 | 4.22 | 1.835 | 19.90 |   1 |   1 |    4 |    1 |
| 21.5 | 120.1 |  97 | 3.70 | 2.465 | 20.01 |   1 |   0 |    3 |    1 |
| 27.3 |  79.0 |  66 | 4.08 | 1.935 | 18.90 |   1 |   1 |    4 |    1 |
| 26.0 | 120.3 |  91 | 4.43 | 2.140 | 16.70 |   0 |   1 |    5 |    2 |
| 30.4 |  95.1 | 113 | 3.77 | 1.513 | 16.90 |   1 |   1 |    5 |    2 |
| 21.4 | 121.0 | 109 | 4.11 | 2.780 | 18.60 |   1 |   1 |    4 |    2 |

Cars with 4 cylinders {.table}

|  mpg |  disp |  hp | drat |    wt |  qsec |  vs |  am | gear | carb |
|-----:|------:|----:|-----:|------:|------:|----:|----:|-----:|-----:|
| 18.7 | 360.0 | 175 | 3.15 | 3.440 | 17.02 |   0 |   0 |    3 |    2 |
| 14.3 | 360.0 | 245 | 3.21 | 3.570 | 15.84 |   0 |   0 |    3 |    4 |
| 16.4 | 275.8 | 180 | 3.07 | 4.070 | 17.40 |   0 |   0 |    3 |    3 |
| 17.3 | 275.8 | 180 | 3.07 | 3.730 | 17.60 |   0 |   0 |    3 |    3 |
| 15.2 | 275.8 | 180 | 3.07 | 3.780 | 18.00 |   0 |   0 |    3 |    3 |
| 10.4 | 472.0 | 205 | 2.93 | 5.250 | 17.98 |   0 |   0 |    3 |    4 |
| 10.4 | 460.0 | 215 | 3.00 | 5.424 | 17.82 |   0 |   0 |    3 |    4 |
| 14.7 | 440.0 | 230 | 3.23 | 5.345 | 17.42 |   0 |   0 |    3 |    4 |
| 15.5 | 318.0 | 150 | 2.76 | 3.520 | 16.87 |   0 |   0 |    3 |    2 |
| 15.2 | 304.0 | 150 | 3.15 | 3.435 | 17.30 |   0 |   0 |    3 |    2 |
| 13.3 | 350.0 | 245 | 3.73 | 3.840 | 15.41 |   0 |   0 |    3 |    4 |
| 19.2 | 400.0 | 175 | 3.08 | 3.845 | 17.05 |   0 |   0 |    3 |    2 |
| 15.8 | 351.0 | 264 | 4.22 | 3.170 | 14.50 |   0 |   1 |    5 |    4 |
| 15.0 | 301.0 | 335 | 3.54 | 3.570 | 14.60 |   0 |   1 |    5 |    8 |

Cars with 8 cylinders {.table}

Set `options(tabtibble.knitr.auto.asis = FALSE)` to go back to writing
directly with [`cat()`](https://rdrr.io/r/base/cat.html) instead, which
does require `results='asis'` on the chunk (and warns when it is
missing).

## Quarto + Typst reports

Each table is wrapped in a fenced Div with a Quarto label
(`#tbl-<label>`), so it can be cross-referenced with `@tbl-<label>` and,
when the report is rendered to a Typst PDF, appears in a Typst list of
tables. Add a label column when you want to choose the label yourself;
otherwise a stable one is derived from the caption, so re-rendering the
same report reproduces the same labels:

``` r

d_tab_labelled <-
  mtcars %>%
  tidyr::nest(table = !"cyl") %>%
  dplyr::mutate(
    caption = glue::glue("Cars with {cyl} cylinders"),
    label = glue::glue("cyl-{cyl}")
  ) %>%
  new_tab_tibble()
d_tab_labelled$label
#> [1] "cyl-6" "cyl-4" "cyl-8"
```

In the Typst document, add a list of tables near the top with:

    ```{=typst}
    #outline(title: [List of Tables], target: figure.where(kind: "quarto-float-tbl"))
    ```

(`"quarto-float-tbl"` is Quarto’s own kind string for a
crossreferenceable table from computational output; the native Typst
`table` kind is for tables written directly in Typst source.)

## Rendering backends

By default, each table is rendered as a Markdown (pipe) table via
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html), so
`tabtibble` itself needs no extra table-formatting package. Set the
`tabtibble.backend` option to `"tinytable"`, `"gt"`, or `"flextable"` to
render plain data.frame tables with that package instead (each package
is only required when you select its backend):

``` r

options(tabtibble.backend = "tinytable")
```

A table you already built with `gt`, `tinytable`, `flextable`, or
`table1` is printed exactly as you built it, using that package’s own
printing method, regardless of `tabtibble.backend`.

Caption and cell text containing Typst-significant characters
(`* _ # @ $ < > \` \[ \]`or a backslash) render literally;`tabtibble\`
escapes them once, for every backend, so you never need to escape them
yourself.

## Topic-grouped listings (`"typst"` backend)

The `"typst"` backend reproduces what LaTeX’s TopicLongTable gave: a
listing sorted by one or more “topic” columns (for example subject, then
analyte) that prints each topic value once, in the first row of its
group, instead of repeating it on every row. The topic columns are the
table’s first columns. When the group runs onto the next page, the
column header repeats at the top of that page and the topic values are
printed again in its first row, so a reader never sees a page of data
with no idea which subject it belongs to. Declare the topic columns with
`topic_cols`; the underlying table must already be sorted by them:

``` r

conc <-
  tibble::tibble(
    subject = rep(c("S001", "S002"), each = 3),
    time    = rep(0:2, times = 2),
    conc    = c(0, 5.1, 4.3, 0, 6.0, 5.2)
  )

d_tab_topic <-
  tibble::tibble(
    table      = list(conc),
    caption    = "Concentrations by subject",
    label      = "conc-by-subject",
    topic_cols = list("subject")
  ) %>%
  new_tab_tibble()

options(tabtibble.backend = "typst")
```

``` r

knit_print(d_tab_topic)
```

| subject | time | conc |
|:--------|-----:|-----:|
| S001    |    0 |  0.0 |
| S001    |    1 |  5.1 |
| S001    |    2 |  4.3 |
| S002    |    0 |  0.0 |
| S002    |    1 |  6.0 |
| S002    |    2 |  5.2 |

Concentrations by subject {.table}

A value repeated at the top of a later page is followed by a
continuation mark, “S001 (continued)”. The `tabtibble_topic_continued`
attribute of the table gives another mark, or `""` for none:

``` r

conc_cont <- conc
attr(conc_cont, "tabtibble_topic_continued") <- "(cont.)"
conc_plain <- conc
attr(conc_plain, "tabtibble_topic_continued") <- ""
```

The mark costs a table nothing. With it, every row is as tall and every
page holds the same rows as without it, and no table is refused because
of it. A table with room for its marks gives it to them: its topic
columns are as wide as their marked values, on every page, and every
repeat has its mark. A table too wide for that is laid out as it is
without a mark, and a repeat in it shows the mark only where the mark
fits on the last line of the repeated value; elsewhere it is the value
alone. (A table that gives a column a share of its width, with a
`tabtibble_widths` value such as `"2fr"`, is laid out that way too.) A
shorter mark, such as “(cont.)”, fits more often.

What topic columns and the mark do cost is compile time, and how much
depends on the Typst version, the machine and the table. Of a long
listing, a table with its topic columns as columns has been measured at
one and a half to three times the compile time of the same cells in a
plain table, and with the default mark at two to three times (the lower
figures under Typst 0.15.1, the higher under 0.14.2); with every topic
column in the heading line (see below) it takes about as long as a plain
table, and with the mark one and a half to two times as long. In a
report whose long listings make that matter,
`tabtibble_topic_continued = ""` avoids the mark’s part.

A topic value is kept in one piece. If a table is so wide that Typst has
to narrow a topic column, its values wrap and every row of a group is as
tall as the group’s wrapped value; and a table whose topic column would
be narrower than a word of its values, or whose topic value would be
taller than a page, is refused when it is compiled, with an error that
names the table and the column and says what to do: more width for the
table, shorter values, or the heading line.

`tabtibble_topic_layout = "header"` takes the topic columns out of the
table’s columns and writes their values in a heading line above each
group’s rows, at the left of the table (“S001”, or with several topic
columns “A, S001”). That line repeats under the column header on every
page the group continues onto, there with the mark at its end (“A, S001
(continued)”) where the line has room for it. It leaves the whole width
of the page to the other columns, at the cost of a line for each group
and each page:

``` r

conc_header <- conc
attr(conc_header, "tabtibble_topic_layout") <- "header"
```

A heading line is never refused, and has limits of its own. Typst lays
it out like any header row: a word in it that is wider than the table
runs over the table’s edge, and a line so tall that it leaves no room
for a row under it on a page runs off the page.

A table with several topic columns can do both: when there is not room
to give every topic column a column, put the outermost ones in the
heading line and keep the others as columns. Give
`tabtibble_topic_layout` one value for each topic column, in their order
or named by them. Here the part is in the heading line (“part: A”) and
the subject stays a column; under each new part the subjects start
again, and on a page the table continues onto both the heading line and
the subject are repeated, each with the mark where it has room:

``` r

conc_parts <-
  tibble::tibble(
    part    = rep(c("A", "B"), each = 6),
    subject = rep(rep(c("S001", "S002"), each = 3), times = 2),
    time    = rep(0:2, times = 4),
    conc    = c(0, 5.1, 4.3, 0, 6.0, 5.2, 0, 4.8, 4.1, 0, 5.5, 5.0)
  )
attr(conc_parts, "tabtibble_topic_layout") <- c(part = "header", subject = "column")
attr(conc_parts, "tabtibble_topic_labels") <- TRUE

d_tab_parts <-
  tibble::tibble(
    table      = list(conc_parts),
    caption    = "Concentrations by part and subject",
    topic_cols = list(c("part", "subject"))
  ) %>%
  new_tab_tibble()
```

Only the outermost topic columns can be in the heading line:
`c("column", "header")` is an error.

Without `topic_cols`, the `"typst"` backend is an ordinary table whose
column header repeats on every page. The other backends ignore
`topic_cols` gracefully: the named columns stay as ordinary columns, so
their values just repeat on every row.

Column alignment defaults to right for numeric columns and left for
everything else; override it with a `tabtibble_align` attribute (a named
character vector of `"left"`, `"right"`, or `"center"`) set on the table
before calling
[`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md).
Topic columns are always left-aligned:

``` r

attr(conc, "tabtibble_align") <- c(subject = "left", time = "center", conc = "right")
d_tab_topic_aligned <-
  tibble::tibble(table = list(conc), caption = "Aligned columns", topic_cols = list("subject")) %>%
  new_tab_tibble()
```

A cell shows the characters of its text, whatever Typst would make of
them as markup. A number is the one exception: in a numeric column the
sign of a negative number, and of a negative exponent, is the
typographic minus sign (U+2212) and not the hyphen-minus R writes. A
column of text, a date and a column name keep the hyphen-minus they
have.

The `"typst"` backend frames the data of every table with a rule under
the column header, which repeats with the header on every page, and a
rule at the end of the table. Four more attributes on the table adjust
it; the other backends ignore them. Those that name or count columns are
about the columns that are not topic columns.

`tabtibble_header_cols` is the number of leading columns that label
their rows; a vertical rule separates them from the rest:

``` r

params <- tibble::tibble(Parameter = c("cmax", "tmax"), Value = c(5.2, 1.0))
attr(params, "tabtibble_header_cols") <- 1
```

`tabtibble_widths` sets the column widths as Typst track sizes:
`"auto"`, a length such as `"3cm"` or `".5in"`, or a fraction of the
remaining width such as `"2fr"`. Name every column, or give the widths
in column order:

``` r

attr(params, "tabtibble_widths") <- c(Parameter = "auto", Value = "1fr")
```

`tabtibble_topic_labels = TRUE` is for the `"header"` topic layout: it
shows each topic value as “: ” (here “subject: S001”) rather than the
value alone, so a topic line says what it is. In the default layout the
column header names each topic column:

``` r

attr(conc_header, "tabtibble_topic_labels") <- TRUE
```

`tabtibble_typst_raw` names columns whose cells are Typst markup, such
as an equation, written without escaping. Any literal text in those
cells must be escaped by the caller. Under the other backends, and under
the markdown fallback outside Quarto, the column is escaped like any
other, so its markup shows as text:

``` r

names_tab <- tibble::tibble(Parameter = c("r.squared", "lambda.z"), Name = c("$r^2$", "$lambda_z$"))
attr(names_tab, "tabtibble_typst_raw") <- "Name"
```
