# inst/extdata

Both folders come from [apb-catalog](https://github.com/anndata-omics-bridge/apb-catalog) and are copied unchanged. `make bundle` in apb-catalog (`scripts/build_bundle.py`) writes them to its `build/apb-catalog-bundle/` and `build/apb-catalog-test-bundle/`. They are never edited by hand; `make update-bundle` replaces both with the archives attached to an apb-catalog release, or, with `BUNDLE_DIR=../apb-catalog/build`, with the folders of a local apb-catalog build.

Each folder's `manifest.json` records the apb-catalog version, the apb2 version and the bundle format it was built with, and lists its files.

## bundle/

What the package looks keys up in. It holds the catalog tables of apb-catalog as CSV files in `data/`, with columns described in `data/schema.sql`, the SQLite schema apb-catalog checks them with:

- `sets.csv`: one row per set, its prefix, purpose and users, and the app that writes fields of the set, if any
- `keys.csv`: the keys each set defines, what each means, its controlled-vocabulary accessions and an optional consumer reference
- `key_locations.csv`: where each key may appear, and how strongly the set's consumers need it there
- `fields.csv`: where each key's field lives in an APB result, per quantification tool and version, app or annotation convention, with an optional mapping note
- `versions.csv`: the software versions apb2 has a parsing rule for

## test-bundle/

The answers the Python implementation gives, which `tests/testthat/test-cases.R` requires the R package to repeat (4.2 MB). It contains no measured data.

- `results.tar.gz`: 49 synthetic APB results, each with two samples and three features, in Parquet and DuckDB, and the 48 with one level also as h5ad; apb2's `.apb.json` record sits beside each. Forty-two are one per apb2 rule level, with every field the rule level keeps, and seven are edge cases (two levels in one result, two with FASTA provenance, an unreviewed rule, SDRF columns, a prolfquapp design, var fields apb2 left out for holding one value). Packed as one archive because their file paths exceed the 100 bytes R packages allow
- `cases/catalog.json`, `cases/data_catalog.json`, `cases/tables.json`: the expected answers of `Catalog`, `DataCatalog` and the catalog tables for every request and result
