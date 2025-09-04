# Installation Instructions for nicetables Package

## For Local Installation (Your Computer)

Your package is already installed! You can use it in any R session with:

```r
library(nicetables)
```

## For Others to Install from GitHub

1. **Prerequisites**: Make sure you have R and the `devtools` package installed:

```r
install.packages("devtools")
```

2. **Install from GitHub** (once you upload your package):

```r
devtools::install_github("yourusername/nicetables")
```

## For Manual Installation (Sharing the Source)

If someone has the package folder, they can install it locally:

1. Download/copy the package folder
2. Open R or RStudio
3. Set working directory to the parent folder containing the package
4. Run:

```r
install.packages(".", repos = NULL, type = "source")
```

Or using R CMD from command line:

```cmd
R CMD INSTALL nicetables
```

## Quick Test

After installation, test with:

```r
library(nicetables)
data(mtcars)
nice_table(head(mtcars[, 1:4]))
```

## Dependencies

The package automatically installs these dependencies:
- dplyr
- knitr  
- kableExtra

## System Requirements

- R version 3.5.0 or later
- Works on Windows, Mac, and Linux
