# QSplit

Split a data frame by one or more columns and save each part in multiple
formats, with consistent readable names, in one command.

Why: a 157,000-row table split into 20 parts x 4 formats (60 files) took
15.4 seconds - less than one manual Save As. Without xlsx, 60 files took
0.76 seconds.

## Install

```r
remotes::install_github("drhanytag81/QSplit")
```

Needs: data.table, qs2, arrow, openxlsx.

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

## Point and click

The package ships a Shiny app for the same job. Load a table, tick the
columns, tick the formats, press split, download a ZIP.

```r
library(QSplit)
QSplitApp()
```

It needs the shiny package, which is not installed with QSplit:

```r
install.packages("shiny")
```

Any format you tick inside the app needs its package too (qs2, arrow,
openxlsx, readxl, zip); the app tells you which one is missing.

*Hany Tageldeen - From messy data to decisions*
