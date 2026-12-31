# QSplit

Split a data frame by one or more columns and save each part in multiple
formats, with consistent readable names, in one command.

Why: a 157,000-row table split into 20 parts x 4 formats (60 files) took
15.4 seconds - less than one manual Save As. Without xlsx, 60 files took
0.76 seconds.

## Install

```r
install.packages("remotes")   # once
remotes::install_github("drhanytag81/QSplit")
```

Needs: data.table. For the extra formats: qs2, arrow, openxlsx (install the
ones you use).

## Use

```r
library(QSplit)

# One format (qs2 is the default)
QSplit(mydata, col = "DR")

# Several formats, full names
QSplit(mydata, col = c("location", "Year"),
       formats = c("xlsx", "csv", "qs2", "parquet"))

# Single letters work too: q, p, c, x. "a" writes everything
QSplit(mydata, col = "DR", formats = "a")
```

Files land in `folder` (default `QSplit_output`), named
`tablename_part.format`.

*Hany Tageldeen - From messy data to decisions*
