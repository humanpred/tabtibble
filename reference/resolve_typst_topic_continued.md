# Resolve the mark that follows a topic value repeated on a later page

Resolve the mark that follows a topic value repeated on a later page

## Usage

``` r
resolve_typst_topic_continued(topic_continued = NULL)
```

## Arguments

- topic_continued:

  `NULL` (the default mark, `"(continued)"`), or the
  `"tabtibble_topic_continued"` attribute: a single string, the mark;
  `""` for no mark.

## Value

The mark, escaped for Typst, or `""` for none.
