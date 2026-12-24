# data

Data frames, statistics, plots and reports, after R's tidyverse.

```sh
scm install data      # needs dabscm 3.0.0; installs the package geo as well
```

The tutorials are in [docs](docs/): start with [data frames and verbs](docs/scm-data.md).
[examples/r-convert.scm](examples/r-convert.scm) translates analyses between R and
`(scm data)` on the command line.

## (scm data)

### Overview

`(scm data)` is a small toolkit for data analysis scripts, modelled on R's
tidyverse (dplyr, tidyr, ggplot2) and pandas: **read → transform → summarise →
chart → report**. It re-exports the `(scm data …)` libraries, so one import is
enough:

| Library | What it does |
|---|---|
| `(scm data frame)` | column-oriented data frames (`tibble`, `make-df`, `df-print`, …) |
| `(scm data verbs)` | `where`, `mutate`, `summarise`, `group-by`, `arrange`, joins, pivots, … |
| `(scm data expr)` | the expression language used inside the verbs |
| `(scm data stats)` | `mean`, `median`, `quantile`, `sd`, `cor`, `freq`, `crosstab`, … |
| `(scm data tests)` | distributions and hypothesis tests as in R: `t-test`, `chisq-test`, `fisher-test`, `lm`, … |
| `(scm data format)` | `fmt-num`, `fmt-pct`, `fmt-pct-change` (Swiss separators by default) |
| `(scm data io)` | CSV, XLSX, JSON, s-expression lines, SQL results, shapefiles, GeoJSON, TopoJSON |
| `(scm data plot)` | ggplot-style charts and maps to SVG, PNG and PDF |
| `(scm data report)` | reports with tables and charts to HTML, Markdown and PDF |
| `(scm data core)` | the missing value `na`, dates, type inference |

It covers the everyday 80 % of analysis work and deliberately stops there: no
lazy evaluation, no modelling beyond linear models and the classic tests, no
interactive charts.

`(scm data r)`, imported on its own, translates analysis code between R
(tidyverse) and `(scm data)` in both directions.

### Common uses

```scheme
(import (scheme base) (scm data))

(define cases (read-csv "cases.csv" 'sep #\; 'col-types '((plz . string))))

(define per-splg
  (-> cases
      (where (= kanton "ZH") (>= year ,from-year))
      (group-by splg year)
      (summarise (n (n)) (points (sum points)))
      (pivot-wider (names-from year) (values-from points) (values-fill 0))
      (arrange (desc 2025))))

(df-print per-splg)

(write-report
  (report (title "Points per SPLG") (date)
          (table ,per-splg (total-row))
          (figure ,(ggplot per-splg (aes (x splg) (y 2025)) (geom-col) (coord-flip))))
  "report.html")
```

### Writing expressions

The verbs are macros that quasiquote their arguments: a bare symbol names a
column, and Scheme values are spliced in with unquote (`,from-year`,
`(in splg ,my-list)`, `(,my-proc points)`). Every verb also exists as a
procedure taking quoted expressions (`df-filter`, `df-mutate`, …) for code that
builds them at run time. The row filter is called `where` and the counting verb
`tally`, so they don't clash with `filter` and `count` of `(srfi 1)`.

### Missing values

Missing cells are `na` (test with `na?`). Aggregates skip it, arithmetic and
comparisons with it give `na`, and a `na` condition counts as false in `where`.

### Script helpers

`script-args` parses `key=value` arguments into typed values (with usage output
for unknown keys and `help`), and `with-timing` prints how long a step took.

## (scm data cluster)

### Overview

Similarity, graphs and clustering in plain Scheme, for data analysis
next to `(scm data …)`:

- sparse vectors (`make-sparse`, any keys) with `cosine-similarity`,
  `jaccard-similarity` and `weighted-jaccard-similarity`
- weighted undirected graphs from an edge list (`make-graph`) or a
  similarity (`similarity-graph`, `knn-graph`)
- community detection: `louvain` (modularity with a resolution; with
  `'refine` every community is split into its connected parts, the
  connectivity guarantee of Leiden), `modularity`
- hierarchical clustering: `hclust` on a `distance-matrix` (average,
  complete, single, ward linkage), `cutree`, `cutree-height`
- `kmeans` (k-means++ start) on dense vectors
- quality: `silhouette`, `adjusted-rand-index`

A membership is a vector of cluster numbers 0..c-1, numbered by size
(largest first). Random steps take a seed, so results are reproducible.

### Common uses

```scheme
;; codes described by their hospital volumes; communities of codes
;; provided by the same hospitals
(define vecs (map (lambda (c) (make-sparse (code-hospital-counts c))) codes))
(define m (louvain (knn-graph vecs 15 cosine-similarity) 1.0 'refine))
(membership-groups m)

;; a dendrogram cut into 8 groups
(define d (distance-matrix vecs (lambda (a b) (- 1 (cosine-similarity a b)))))
(cutree (hclust d 'average) 8)
```

## (scm data core)

### Overview

The base shared by the `(scm data …)` libraries: the missing value `na`, a
calendar date type (days since 1970-01-01, e.g. `(ymd->day 2024 3 11)`,
`string->day` for ISO and DD.MM.YYYY), value and column type detection, and the
string parsing and type inference used by the readers.

## (scm data expr)

### Overview

The expression language of the data-frame verbs. A bare symbol names a column;
numbers, strings and quoted data are constants; `,x` splices in a Scheme value
and `(,proc a b)` calls a Scheme procedure per row. Expressions are compiled
once per verb into closures over the row index.

The vocabulary covers arithmetic, comparison (numbers, strings, symbols,
dates), logic, `if`/`case-when`/`in`/`coalesce`, string and date functions,
aggregates (`n` `sum` `mean` `median` `quantile` `sd` …) and window functions
(`lag` `lead` `cumsum` `rank` `share` …). Add functions with
`define-df-function`.

### Common uses

```scheme
(mutate df (share (/ points (sum points)))            ; per group when grouped
           (band (case-when ((< points 10) 'low) ((< points 50) 'mid) (else 'high))))
(define-df-function 'sq 'scalar (lambda (x) (* x x)))
```

## (scm data format)

### Overview

Formatting for reports, tables and chart axes, rounding half away from zero.
The parameter `data-locale` holds the separators (Swiss `'` and `.` by default);
`na-string` the text for missing values.

### Common uses

```scheme
(fmt-num 24973.25 1)              ;; => "24'973.3"
(fmt-pct 0.2345)                  ;; => "23.5 %"
(fmt-pct-change 20316 24973)      ;; => "+23 %"
(fmt-si 12345)                    ;; => "12.3k"
```

## (scm data frame)

### Overview

A data frame is an immutable table of named columns (vectors of equal length),
like an R tibble or a pandas DataFrame. Operations return new frames and share
unchanged columns. Cells are numbers, strings, booleans, dates, symbols, lists
or `na`. A frame may carry grouping columns, set by `group-by`.

### Common uses

```scheme
(define df (tibble (splg 'BEW8 'GYN2) (points 6441 1728)))
(df-print df)                      ; aligned text table with column types
(df-column df 'points)             ;; => #(6441 1728)
(df-row df 0)                      ;; => ((splg . BEW8) (points . 6441))
(alists->df '(((a . 1)) ((a . 2) (b . "x"))))   ; rows as alists
```

## (scm data io)

### Overview

Reading and writing data frames. Options follow the required arguments as a
quoted property list. Column types are inferred (integers, reals, booleans,
dates, strings; values with leading zeros such as `"007"` stay strings) unless
`'col-types` names them.

| Format | Read | Write |
|---|---|---|
| CSV (RFC 4180) | `read-csv`, `read-csv-string`, `csv-for-each` (streaming) | `write-csv` |
| XLSX | `read-xlsx` | `write-xlsx` (one or more sheets) |
| JSON | `read-json-records`, `read-jsonl` | `write-json-records`, `write-jsonl` |
| s-expression lines | `read-sexp-lines` | `write-sexp-lines` |
| SQL | `query-result->df` (pg-query / ss-query results) | |
| Geometry | `read-sf` (shapefile, GeoJSON, TopoJSON), `features->df` | `write-geojson`, `df->features` |

### Common uses

```scheme
(read-csv "cases.csv" 'sep #\; 'decimal #\, 'col-types '((plz . string)))
(write-xlsx `(("2024" . ,df24) ("2025" . ,df25)) "points.xlsx")
(read-sexp-lines "splg.scm" 'list-cols '(operateure) 'add '((year . 2024)))
(query-result->df (pg-query conn "SELECT splg, pts FROM mfzo_summary"))
(read-sf "gemeinden.topojson" 'layer "gemeinden")   ; properties + a geometry column
```

## (scm data plot)

### Overview

Charts and maps in the style of ggplot2, rendered to SVG (SXML), PNG and PDF
(vectors, with embedded text). A plot is a data
frame plus specs: aesthetics, geoms (`geom-col` `geom-bar` `geom-line`
`geom-point` `geom-area` `geom-histogram` `geom-boxplot` `geom-text`
`geom-hline` `geom-vline`), labels, scales, `coord-flip`, `facet-wrap` and a
theme. The look is fixed and restrained: thin bars with rounded data ends,
2px lines, hairline gridlines, a colour-blind-checked palette of eight colours
in fixed order, a legend from two series on, `<title>` tooltips, light and dark
colours via CSS classes.

Maps, as with R's sf: `geom-sf` draws the geometry column of a frame read with
`read-sf` (shapefile, GeoJSON, TopoJSON) — polygons filled by the `fill`
aesthetic, lines, points, or outlines only with `(fill none)` — and
`geom-sf-text` labels regions (larger ones first, leaving out labels that
would overlap). A numeric fill is classed with `scale-fill-steps`: quantile,
equal or explicit breaks, one-sided ramps (blue, green, orange, red, violet)
or two-sided ones around a midpoint (blue-red, …), a no-data class.
`coord-sf` picks the projection (lon/lat data is drawn equirectangular by
default, projected data such as LV95 as it is).

### Common uses

```scheme
(save-plot (ggplot df (aes (x splg) (y points) (fill model))
             (geom-col (position dodge) (labels #t))
             (coord-flip)
             (labs (title "MFZO points") (x #f) (y "Points")))
           "points.png")
(bar-chart df 'splg 'points)        ; quick charts: bar-chart line-chart scatter-plot histogram

;; a choropleth: cantons joined with values, classed in five quantiles
(define kt (left-join (read-sf "cantons.shp") shares (by (KANTONSNUM . kt))))
(save-plot (ggplot kt (aes (fill share) (label NAME))
             (geom-sf) (geom-sf-text)
             (scale-fill-steps (n 5) (palette blue) (labels pct))
             (labs (title "Share per canton") (fill "Share")))
           "map.pdf")                ; .svg, .png or .pdf
```

## (scm data r)

### Overview

Translates analysis code between R and `(scm data)`, best effort, in both
directions. It covers the common subset of the tidyverse: pipes (`%>%`, `|>`),
the dplyr and tidyr verbs, readr/readxl/writexl/sf input and output, ggplot2
chains (geoms, `labs`, scales, facets, maps with `geom_sf`), the stats tests
and `lm`.

- **R → Scheme**: `r->scm-string` (or `r-file->scm`) parses R with its real
  grammar (precedence, newlines, named arguments, formulas, functions) and maps
  pipes to `->`, verbs to verbs and ggplot `+` chains to `ggplot` forms. Inside
  verbs a name is a column unless the script assigned it, then it is spliced in
  with unquote. What has no counterpart is marked `(r:unsupported "…")` inline
  or `;; TODO (R): …` for a whole statement or step, and listed as the second
  value; the translation never fails.
- **Scheme → R**: `scm->r-string` (or `scm-file->r`) writes pipe-style R with
  the `library()` calls it needs; values unquoted into verb expressions become
  `!!`, reports become R Markdown (`report->rmd`). Unknown forms become R calls
  with R-style names, or `stop("TODO scheme: …")`.

`r-parse`/`r-deparse` give access to the R syntax tree, `scm-pretty` to the
code printer.

### Common uses

```scheme
(import (scm data r))

(let-values (((code unsupported) (r-file->scm "analysis.R")))
  (display code))
(display (scm-file->r "analysis.scm"))
```

From the shell: `scm examples/r-convert.scm analysis.R` (or `analysis.scm`).

## (scm data report)

### Overview

Reports as data: `report` quasiquotes a list of blocks (title, headings,
paragraphs with inline markup, lists, notes, code, tables from data frames and
figures from plots), rendered to a self-contained HTML page (light and dark
theme, inline SVG charts, table of contents), to GitHub-flavoured Markdown
with the figures written as PNG or SVG files next to it, or to PDF
(`report->pdf`): A4 pages with embedded fonts, tables whose header repeats
after a page break, figures as vector graphics, the headings as bookmarks and
a footer with the title and page numbers.

### Common uses

```scheme
(write-report
  (report (title "MFZO v1 vs v2") (date)
          (h2 "Points")
          (p "Totals rise by " (b ,(fmt-pct-change a b)) ".")
          (table ,per-splg (columns (splg "SPLG") (v1 "2024 v1" num)) (total-row))
          (figure ,plot (caption "Points per SPLG")))
  "report.html")                    ; or "report.md", "report.pdf"
```

## (scm data stats)

### Overview

Descriptive statistics on lists or vectors (`na` skipped): `sum` `mean`
`weighted-mean` `median` `quantile` (R type 7) `var` `sd` (n-1) `iqr`
`value-range` `cumsum` `ranks` `zscore` `cov` `cor` (Pearson or Spearman)
`pct-change` `lm-simple`, and as data frames `freq`, `crosstab` and
`histogram-bins`.

### Common uses

```scheme
(quantile '(1 2 3 4) 0.25)          ;; => 1.75
(cor xs ys 'spearman)
(df-print (freq (df-column cases 'splg) 'by-count))
```

## (scm data tests)

### Overview

Probability distributions and hypothesis tests that follow R's `stats`
package: the same names, defaults, p-values and confidence intervals (checked
against R). Tests take lists or vectors, or a data frame and a formula such as
`'(extra ~ group)`; options come as `'key value` pairs (`'alternative 'less`,
`'conf-level 0.9`, `'paired #t`, …).

| Area | Procedures |
|---|---|
| Distributions | `dnorm` `pnorm` `qnorm`, `dt` `pt` `qt`, `dchisq` `pchisq` `qchisq`, `dF` `pf` `qf`, `dbeta` `pbeta` `qbeta`, `dbinom` `pbinom` `qbinom`, `dpois` `ppois`, `lgamma`, incomplete gamma and beta |
| Location | `t-test` (one sample, Welch, pooled, paired), `wilcox-test` (exact or normal approximation, as R) |
| Counts | `chisq-test` (contingency table or goodness of fit), `fisher-test` (2×2), `binom-test`, `prop-test` |
| Association | `cor-test` (Pearson, Kendall, Spearman) |
| Distribution | `shapiro-test`, `ks-test` (one and two samples) |
| k groups | `oneway-test` (Welch or classic ANOVA), `kruskal-test` |
| Multiple tests | `p-adjust` (holm, hochberg, bonferroni, BH, BY) |
| Linear models | `lm` (QR; factors dummy-coded), `lm-summary`, `lm-print`, `predict` |

A test returns an `htest`: `htest-print` writes it in R's layout, `htest-ref`
reads one value, `tidy` turns it into a one-row frame like broom's.

`dF` is the F density (R's `df`), renamed so it does not take the name every
script gives its data frame.

### Common uses

```scheme
(define h (t-test sleep '(extra ~ group)))
(htest-print h)                       ; t = -1.8608, df = 17.776, p-value = 0.07939
(htest-ref h 'p-value)
(df-print (tidy (chisq-test (crosstab (df-column d 'a) (df-column d 'b)))))
(lm-print (lm mtcars '(mpg ~ wt + hp)))
(p-adjust ps 'BH)
```

## (scm data verbs)

### Overview

dplyr/tidyr-style operations. Each is a macro (columns as bare names, Scheme
values via unquote) and a procedure (`df-…`, with quoted expressions). `->`
threads a frame through a pipeline.

| Rows | `where` `arrange` `distinct` `head` `tail` `slice` `sample-n` |
|---|---|
| Columns | `select` `rename` `mutate` `transmute` `relocate` `pull` |
| Groups | `group-by` `ungroup` `summarise` `tally` `add-count` |
| Combining | `left-join` `inner-join` `full-join` `semi-join` `anti-join` `bind-rows` `bind-cols` |
| Reshaping | `pivot-longer` `pivot-wider` `unnest-longer` `separate` |
| Missing | `drop-na` `replace-na` `fill-down` `fill-up` |

### Common uses

```scheme
(-> pts
    (where (in splg ,mfzo-splgs))
    (group-by splg year model)
    (summarise (points (sum points)))
    (pivot-wider (names-from year model) (values-from points))
    (left-join limits (by splg)))
```
