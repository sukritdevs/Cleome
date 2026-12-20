# Idea: interactive group comparison matrix

A matrix that shows **where two groups differ**, instead of leaving the reader to compare two
correlation tables cell by cell.

Status: working prototype, written 2026-12-11 while analysing a two-site scale validation.
**Now integrated into Cleome (2026-12-12)**: see `R/helpers_group_matrix.R` and `inst/extdata/group_matrix_template.html`.
It appears as the "Difference matrix" tab on Compare Groups and in the Group differences tab of the EGA pipeline.
This folder is kept as the original standalone prototype. The demo uses simulated data; no participant data belongs here.

## Try it

```sh
Rscript example.R      # needs jsonlite; writes example.html
```

## Files

| File | What it is |
|---|---|
| `group_matrix.R` | Computes the numbers and writes the page |
| `widget_template.html` | The whole front end: plain HTML, CSS and JS, no libraries |
| `example.R` | Simulated-data demo |

## What the user sees

- **Difference view** (default): group A minus group B. Cells that differ are shaded (blue = higher
  in A, orange = higher in B, darker = bigger gap). Cells that do not differ are grey.
- **A / B / Full views**: ordinary correlations with stars; differing cells are boxed, so the
  differences stay visible after switching.
- **Detail panel**: click, hover or tab to a cell to see all groups as bars around zero, with n and
  the p-value of the difference. It opens on the largest difference.

## How it works

1. R computes one correlation matrix per group and a matrix of p-values for the differences.
2. That is serialised to JSON and substituted for `__DATA__` in the template.
3. The JS draws the lower triangle and redraws on view change. Nothing talks to a server.

Data contract:

```text
{ labels: [k], groups: [nameA, nameB], alpha: 0.05, test: "Fisher's z test",
  a:    { r: [k][k], p?: [k][k], n?: [k][k] },
  b:    { r: [k][k], p?, n? },
  full?: { r, p?, n? },
  pdiff: [k][k]          // null = not tested
}
```

Difference test for plain correlations (independent groups):

```r
z <- (atanh(r_a) - atanh(r_b)) / sqrt(1 / (n_a - 3) + 1 / (n_b - 3))
p <- 2 * pnorm(-abs(z))
```

## Design choices worth keeping

- Lead with the difference, not with two tables.
- Shade only differences that pass the test, so noise does not draw the eye.
- Colour is never the only signal: the sign is printed and differing cells are bold or boxed.
- Cells are real buttons with `aria-label`s, so it works from the keyboard.
- Pairwise n is computed per cell, so missing data does not distort the test.

## Limits

- Exactly two groups.
- No correction for multiple comparisons (the page says so). Adjust `pdiff` before passing it in
  if you want Holm or FDR.
- Fisher's z assumes independent groups and Pearson correlations.
- The "Full" correlation can fall outside both group values when the groups differ in their means.

## Why it is worth building in

On first use it surfaced two data errors that the pooled tables had hidden: one scale had been
pasted from the wrong rows for one group, and a set of items did not match between the two surveys.
Showing group differences is a data-quality check as much as a result.

## Bringing it into Cleome

The natural home is the comparison page (`R/mod_comparison.R`), which already runs
`NetworkComparisonTest::NCT()` pairwise, matching this two-group design.

**Do not use Fisher's z on network edges.** Regularised partial correlations need the permutation
test Cleome already runs. Pass its results in with `group_matrix_from_matrices()`.

Sketch (untested against a real NCT object):

```r
# w1, w2: the two estimated weight matrices; nct: the NCT result with edge tests
vars <- colnames(w1)
pm <- matrix(NA_real_, length(vars), length(vars), dimnames = list(vars, vars))
e <- nct$einv.pvals                       # columns Var1, Var2, "p-value"
i <- match(as.character(e$Var1), vars)
j <- match(as.character(e$Var2), vars)
pm[cbind(i, j)] <- pm[cbind(j, i)] <- e[["p-value"]]

x <- group_matrix_from_matrices(w1, w2, pm, groups = c(name1, name2),
                                test = "the Network Comparison Test")
group_matrix_html(x, out_file, title = "Edge differences")
```

Embedding options, easiest first:

1. Add the HTML file to the export bundle / report download.
2. Show it in the app with `tags$iframe(srcdoc = paste(readLines(out_file), collapse = "\n"), ...)`,
   which avoids CSS and id clashes.
3. Turn it into an `htmlwidget` if cells should drive other outputs (for example highlighting the
   edge in the network plot).

To do on the way in:

- Move the English strings in the template into `i18n_strings_en.R` / `i18n_strings_es.R`.
- Match Cleome's theme (the colours are CSS variables on `.gm`).
- The template uses `id="gm"`; make it unique if two are on one page without iframes.

## Ideas to take further

- More than two groups: dropdowns to pick any pair, or a small-multiples view.
- A toggle for multiple-comparison correction.
- Sort or filter to "largest differences first".
- The same layout for edge weights, loadings or reliabilities across groups.
