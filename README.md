
<!-- README.md is generated from README.Rmd. Please edit that file -->

<!-- badges: start -->

**Stable branch** [![Stable checks and desktop
builds](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/actions/workflows/desktop-build.yaml/badge.svg?branch=master)](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/actions/workflows/desktop-build.yaml?query=branch%3Amaster)
[![Last commit on
master](https://img.shields.io/github/last-commit/ZhangLabUKY/CytokineProfileShinyApp/master.svg)](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/commits/master)

**Development branch** [![Development checks and desktop
builds](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/actions/workflows/desktop-build.yaml/badge.svg?branch=devel)](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/actions/workflows/desktop-build.yaml?query=branch%3Adevel)
[![Last commit on
devel](https://img.shields.io/github/last-commit/ZhangLabUKY/CytokineProfileShinyApp/devel.svg)](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/commits/devel)
[![Development](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

[![CodeFactor](https://www.codefactor.io/repository/github/zhanglabuky/cytokineprofileshinyapp/badge)](https://www.codefactor.io/repository/github/zhanglabuky/cytokineprofileshinyapp/overview/devel)
[![codecov](https://codecov.io/gh/zhanglabuky/CytokineProfileShinyApp/branch/devel/graph/badge.svg?token=0SIQVV5WD3)](https://app.codecov.io/gh/zhanglabuky/CytokineProfileShinyApp/tree/devel)

<!-- badges: end -->

# CytokineProfile Shiny Application <a href="https://shinyinfo.cytokineprofile.org/"><img src="man/figures/logo.png" alt="CytokineProfileShiny App website" align="right" height="134"/></a>

CytokineProfile Shiny helps researchers prepare, visualize, and analyze
cytokine measurements. Use biologically meaningful cutoffs for quality
control, assess distributional symmetry to guide transformations, and
explore the data with summary statistics and plots. The app also
supports univariate and multivariate analyses. For scripted analysis,
the CytoProfile R package is available on
[GitHub](https://github.com/saraswatsh/CytoProfile) and
[CRAN](https://cran.r-project.org/package=CytoProfile).

## Run the app

Open the [web app](https://shiny.cytokineprofile.org) or use a desktop
installer from [GitHub
Releases](https://github.com/ZhangLabUKY/CytokineProfileShinyApp/releases).
Stable desktop releases come from `master`. The `dev-latest` prerelease
tracks successful desktop builds from `devel`. You can install the
stable and development apps side by side.

| Platform | Installer | Setup |
|----|----|----|
| Windows x64 | `.exe` | Run the installer. R and the required R packages are bundled. |
| macOS, Apple Silicon or Intel | `.dmg` | Choose the installer for your Mac. R and the required R packages are bundled. See the desktop guide if startup reports a missing X11 library. |
| Linux x64 | `.AppImage` | Install the matching version of R and run the accompanying `install-linux-dependencies.R` script. |

See the [desktop guide](desktop/README.md) for installation steps, Linux
setup, and release details. The publishing workflow requires all five R
CMD checks and all four installer builds to pass for the same commit.

## Features

- Data Upload & Built-in Data Options: Upload your own data files (CSV,
  TXT, Excel) or choose from built-in datasets.

- Dynamic Column Selection & Filtering: Easily select columns and apply
  filters based on categorical variables to focus your analysis.

- Multiple Analysis Functions:

  - Choose from several analysis functions, including but not limited
    to:
    1.  Univariate Analysis (e.g., T-test/Wilcoxon/ANOVA/Kruskal-Wallis)
    2.  Boxplots
    3.  Error-Bar Plots
    4.  Dual-Flashlight Plot
    5.  Heatmap
    6.  Principal Component Analysis (PCA)
    7.  Random Forest
    8.  Skewness/Kurtosis
    9.  Sparse Partial Least Squares - Discriminant Analysis (sPLS-DA)
    10. Multivariate INTegrative Sparse Partial Least Squares -
        Discriminant Analysis (MINT sPLS-DA)
    11. Two-Sample T-Test
    12. Volcano Plot
    13. Extreme Gradient Boosting (XGBoost)
    14. Correlation Plots
    15. Partial Least Squares Regression

- View results in the app and download plots or tables. Available
  formats include PDF, PNG, JPEG, TIFF, SVG, and CSV. Multiple files may
  download as a ZIP archive.

- Step-by-Step Wizard Navigation: A guided process takes you through
  data upload, column selection, configuration of analysis options, and
  result display.

- Theme Toggle: Switch between Light and Dark themes to suit your visual
  preference.

- Inline Help & Tooltips: Detailed helper text accompanies each input
  field to assist with configuration and interpretation.

## Application Workflow

The app is structured as a multi-step wizard:

### Step 1: Data Upload

- File Input: Upload your own data file (CSV, TXT, Excel).
  - For Excel files, choose one sheet.
- Optional Data Editor: Continue directly after uploading, or edit
  first. Save & Use commits edits; Cancel discards them.
- Built-in Data: Choose from built-in data sets.

### Step 2: Column Selection and Filtering

- Column Selection: Choose the columns to analyze.
- Transformation: Use Configure Transformation to choose log2, log10, or
  Z-score and the numeric columns to transform, then click Apply. Cancel
  keeps the previous settings.
  - Preview data distribution with and without transformation.
- Convert columns to categorical variables.
- Convert selected columns back to numeric while keeping non-parsable
  values as missing.
- Automatically recognize more numeric-looking columns even when common
  missing-value tokens are present.
- Filter Data: Apply filters to categorical variables.
- Missing Value Handling: Choose columns with missing data and an
  imputation method. Use Undo missing-value treatment in the same dialog
  to restore missing values while keeping other preprocessing choices.

### Step 3: Analysis Selection

- Select Analysis Function: Choose from a variety of analysis functions.

### Step 4: Analysis Options

- Configure Options: Adjust parameters based on the selected analysis.

### Step 5: Results

- View Results: Display results within the app.
- Download plots or tables in the available formats.

## Run locally from R

With R 4.4 or later, install the Shiny app package and launch it from
the R console, including in RStudio.

``` r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("ZhangLabUKY/CytokineProfileShinyApp")
CytokineProfileShinyApp::run_app()
```

See the [CytokineProfile
documentation](https://shinyinfo.cytokineprofile.org/) for tutorials and
examples.

## License

This project is licensed under the GPL (\>= 2) License - see the
[LICENSE](LICENSE.md) file for details.

## Contact

For questions or support, please contact the package maintainer:

- Shubh Saraswat - [Email](mailto:shubh.saraswat00@gmail.com)
