
<!-- README.md is generated from README.Rmd. Please edit that file -->

# InvalidatingSDMs

<!-- badges: start -->

<!-- badges: end -->

InvalidatingSDMs is a package of functions written to explore how well
SDMs validate on presence-absence data. It uses the data provided in the
disdat package.

This is being developed as a package because the numner of functions was
increasing, so this is a better way of keeping control of everything.

## Installation

You can install the development version of InvalidatingSDMs like this:

``` r
devtools::install_github("https://github.com/oharar/maxnet")
devtools::install_github("https://github.com/oharar/InvalidatingSDMs")
```

Currently you also need to install maxnet from this GitHub fork rather
than the original or CRAN: this package uses some functionality
(e.g. control of weights) not in the CRAN version. The package needs at
least version 0.1.5: the CRAN version is 0.1.4.

The package has at least minimally acceptable documentation, so don’t be
surprised if you end up confused.

## Functions

There are a bunch of functions (at the time of writing, probably too
many):

Functions to read data from disdat

    - `GetPOData()`: gets presence only data
    - `GetPAData()`: gets presence absence data
    - `GetData()`: gets both PO and PA data
    - `ConverFactors()`: internal function to create factors and merge some classes.

Functions to fit a model to a species data set

    - `FitGAM()`: Fit a GAM
    - `FitGLM()`: Fit a GLM
    - `FitMaxEnt()`: Fit a MaxEnt model
    - `FitRF()`: Fit a random forest
    - `FitAModel()`: Fit one of the models above (if implemented) to the PA and 
    PO data, and also use the predictions from the PO model as a predictor on 
    the PA data in a GLM.

Some Other Functions

    - `CalcFitStats()`: Calculate goodness of fit statistics from probabilities and PA data
