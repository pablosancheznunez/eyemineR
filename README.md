# eyemineR

**Mining and analysing open eye-tracking data in R.**

| Step | Functions |
|---|---|
| Find and get | `et_catalogue()`: curated catalogue of open eye-tracking datasets; `et_files()`, `et_download()`, `et_read()`: access through the OSF, figshare and Zenodo APIs |
| Harmonise | `et_harmonise()`, `et_presets()`, `et_schema()`: device exports to a common schema aligned with Eye-Tracking-BIDS |
| Assess | `et_quality()`: sampling rate, data loss, RMS sample-to-sample precision, off-screen gaze |
| Analyse | `et_fixations_idt()` (I-DT; Salvucci & Goldberg, 2000), `et_aoi()`, `et_aoi_metrics()`; reading: `et_assign_words()`, `et_reading_measures()` (FFD, gaze duration, go-past, TRT, skips, regressions) |
| Share | `et_metadata()`, `et_fair_check()`, `et_write_bids()`, `et_read_bids()` |

The catalogue, schema, presets and metadata fields are shipped as versioned
CSV files in `inst/extdata/`. Additions (new datasets, new device presets)
are welcome.

## Installation

```r
install.packages("eyemineR")
```

## Example

```r
library(eyemineR)

et_catalogue("reading")
provo <- et_read(et_download("provo", pattern = "\\.csv$")[1])

et_reading_measures(et_example_reading, words = et_example_words)

s <- et_harmonise(et_example_file("pupil_labs_gaze"),
                  preset = "pupil_labs_cloud", participant = "P01")
et_quality(s)

fx <- et_aoi(et_fixations_idt(et_example_samples), et_example_aois)
et_aoi_metrics(fx)

et_write_bids(et_example_samples, "my_dataset", task = "webpages",
              meta = et_metadata(Manufacturer = "...", License = "CC-BY-4.0"))
```

See `vignette("eyemineR")`.

## Citation

Run `citation("eyemineR")`, and cite the original datasets you reuse.
