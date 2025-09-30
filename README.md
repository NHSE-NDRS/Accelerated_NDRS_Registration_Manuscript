
<!-- README.md is generated from README.Rmd. Please edit that file -->

# standard_project_template

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

<!-- badges: end -->

This repo is to be used as a template for standard NDRS projects being
added to the NHSE-NDRS GitHub organisation.

Authors/maintainers: <claire.welsh8@nhs.net> (DCEW),
<roger.cherry@nhs.net> (rogercherry)

*Elements to include in a README:*

- Lifecycle stage badge
- Instructions on how to download and install this project.
- Why does this repo exist? Who wrote it? Describe the project
- Which work programme and Jira ticket(s) is it related to?
- What (non-standard) code elements are included and how are they meant
  to work together
- How can people contribute? GitHub Issues? PRs? email?
- If you have a Confluence page for the project, link to it in the
  README.

To use/save out the OPEN_CODE_CHECKLIST (as an HTML):

1.  Open the OPEN_CODE_CHECKLIST.Rmd

2.  Add the relevant analyst and repo details to the top lines.

3.  To indicate that your (WHOLE) repo has met the criterion, within the
    relevant box, paste “emoji::emoji(”check_mark_button”)” (or just add
    an x) within an inline R code segment. It will look a little like
    this:

``` r
- [`r emoji::emoji("check_mark_button")`] Does your code have an appropriate licence and copyright notice?  (**Mandatory**)
```

If the repo fails on any section, write notes on the Rmd to alert the
repo owners to WHY it fails, and WHERE.

4.  Once all relevant boxes are assessed, save the Rmd then render the
    Rmd using the code below, substituting your desired file path and
    the location of the Rmd:

``` r
checklist_location = ""
destination = ""
rmarkdown::render(paste0(checklist_location, "OPEN_CODE_CHECKLIST.Rmd"), output_file = "OPEN_CODE_CHECKLIST", 
                  output_dir = destination)
```

5.  After all items have been assessed, put your recommendation at the
    top, which is either:

<!-- -->

    a.    "PASSED - SAFE FOR PUBLISHING IN OPEN"
    b.    "DO NOT PUBLISH - minor changes needed."
    c.    "DO NOT PUBLISH - major changes needed."

6.  If the repo passed, the repo owner can then save the HTML checklist
    output, and change the visibility of the repo to Public
    (Settings\>Danger Zone\>Change Visibility) and can add the following
    to their badge to the top of their README to indicate this status:

``` r
![](https://img.shields.io/badge/open_code_checklist-PASSED-brightgreen)
```
