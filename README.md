
<!-- README.md is generated from README.Rmd. Please edit the README.Rmd. file -->

# Analysis for the ‘Accelerated cancer registration from the National Disease Registration Service to support the NHS-Galleri trial’ manuscript

This code repository contains the analysis for the ‘Accelerated cancer
registration from the National Disease Registration Service to support
the NHS-Galleri trial’ manuscript.

This analysis assesses timeliness, transitions between registration
types and concordance of the accelerated cancer registration data for
NHS-Galleri trial participants at 6, 11, and ≥19 months after diagnosis.

<!-- badges: start -->

[![status:
active](https://github.com/GIScience/badges/raw/master/status/active.svg)](https://github.com/GIScience/badges#active)

<!-- badges: end -->

## To clone the repository:

``` shell

git clone https://github.com/NHSE-NDRS/Accelerated_NDRS_Registration_Manuscript.git
cd Accelerated_NDRS_Registration_Manuscript
```

## Contact:

If you have any questions regarding this repository please contact the
team mailbox at <ndrsenquiries@nhs.net>

Repository owner: Specific Cross Cutting Projects Functional Team from
the National Disease Registration Service, which is part of NHS England.

## Running this analysis:

1.  Functions are stored in the functions.R script. This function is a
    project specific function but could be adapted for other similar
    work.
2.  Required parameters and packages are stored in 00_setup.R
3.  Analytical code is in 01_analysis.Rmd. **Do not knit this file - use
    02_run.R**
4.  The code to run the analysis is in 02_run.R. Specify the file name
    and version within 00_setup.R.

#### License

The codebase is released under the MIT License. This covers both the
codebase and any code in the documentation.

Any HTML or Markdown documentation is [© Crown
Copyright](https://www.nationalarchives.gov.uk/information-management/re-using-public-sector-information/uk-government-licensing-framework/crown-copyright/)
and available under the terms of the [Open Government Licence
v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).

The data is signed off as non-disclosive and is released under an [Open
Government Licence
v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).
You are free to copy, publish, distribute and transmit the information,
and to adapt it and include it in your own products.

The attribution statement that must be included with any reuse of the
data is:

*This work uses data that has been provided by patients and collected by
the NHS as part of their care and support. The data is collated,
maintained and quality assured by the National Cancer Registration and
Analysis Service, which is part of NHS England (NHSE).*
