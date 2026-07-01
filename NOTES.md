# Publication Notes

## Rendering fixed

This `.Rmd` now renders cleanly end to end with `rmarkdown::render(..., output_format = "github_document")`. These are the fixes that mattered:

1. `heplots` pulls in `rgl`, which normally needs an OpenGL graphics context. Headless machines and CI runners may not have one. Adding `options(rgl.useNULL = TRUE)` before package loading forces a null graphics device.
2. `MVN` v6 renamed several arguments and output fields. The `mvn-test` chunk now uses the current API.
3. Every Ralston cereal in this dataset has the same serving weight, which makes the `mfr:weight` interaction rank-deficient for that group. The code handles this with `car::Anova(..., singular.ok = TRUE)`.
4. The original "Statistical Conclusions" section had hardcoded text instead of computed values. It claimed a borderline manufacturer effect, but the fitted model returns p < .0001. The conclusions now pull from `mv_df`, `univariate_results`, `rating_pairs`, and `emm_rating`.
5. **`kableExtra`'s HTML table styling vs. `github_document` output.** Added `always_allow_html: true` to the YAML header so the HTML-styled tables (`kable_styling()`, `row_spec()`, etc.) render inside the GitHub-flavored Markdown output instead of erroring the knit.

## Data source

`data/cereal.csv` matches the well-known public "80 Cereals" dataset (originally Data and Story Library, widely mirrored on Kaggle) - 77 cereals, standard nutrition-label fields. Safe to publish; add the citation link from the README if you can confirm the exact mirror you're using.

## Business framing

The "Food Distribution Co." analyst persona in the report's author line is a fictional wrapper used to frame the analysis as a business case study rather than a technical-report exercise - it does not misrepresent the data, which is the real public cereal dataset.

## Statistical honesty check

The corrected analysis reports the multivariate manufacturer effect as significant (p < .0001). Do not revert this to the old "approaching significance, p ~ .08" language; that value was typed by hand and did not come from the model.

## Cleanup performed (this pass)

- Added an explicit "Data quality check" section (shape, missing values, duplicates, variable types, sentinel-coding check) before Data cleaning.
- Added `ggsave()` calls exporting 4 key visuals to `images/`.
- Fixed the three rendering issues above and the hardcoded-conclusions bug.
- Changed the data load path from `cereal.csv` to `data/cereal.csv` to match this repo's folder structure (done in an earlier pass).
