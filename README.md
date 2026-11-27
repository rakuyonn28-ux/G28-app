# G28-app: Cancer RNA-seq Explorer and Classifier

G28-app is a Shiny application for exploring a five-class cancer RNA-seq
dataset and predicting tumor type from gene expression profiles. It ships the
runtime data pack and three frozen classifiers, so it runs without any training
step or external download.

## What the app does

The app has seven pages:

- **Dashboard** shows dataset composition and a PCA overview of all samples.
- **Dataset Explorer** filters and browses the expression matrix, with a gene
  dictionary.
- **Feature Explorer** compares, correlates, and heatmaps selected genes across
  classes.
- **Downloads** exports the full matrix or a class subset as gzipped CSV.
- **Prediction** scores new samples through three routes: manual entry of model
  features, CSV upload, or a pathway-score table.
- **Models** documents each classifier, its inputs, and its evaluation status.
- **Help** explains input formats, limits, and interpretation.

## Dataset

The bundled pack contains 801 samples and 20,531 genes across five tumor types:

| Class | Samples |
|---|---|
| BRCA | 300 |
| KIRC | 146 |
| COAD | 78 |
| LUAD | 141 |
| PRAD | 136 |

The data derive from the public UCI *Gene Expression Cancer RNA-Seq* dataset
(TCGA PANCAN subset). Sample and gene keys are anonymized (`sample_0` through
`sample_800`, `gene_0` through `gene_20530`), and expression units are
undocumented. Values are on the supplied `log2(norm_count + 1)` scale.

## Models

| Model | Engine | Input | Evaluation |
|---|---|---|---|
| `main_v01` | multinomial logistic regression (`nnet::multinom`) | 100 fixed genes | no independent test |
| `panel_v01` | lasso-penalized multinomial regression (`glmnet`) | 15 fixed genes | held-out split, balanced accuracy 0.9898 |
| `pathway_v01` | Hallmark pathway scores | gene set scores | held-out split |

Each model has a card in `app/models/`. Probabilities are model output, not a
diagnosis or a clinical risk score.

## Requirements

- R 4.6 (used to build and test; older versions are untested)
- The package versions pinned in `app/renv.lock`

## Run locally

```sh
git clone <repository-url>
cd G28-app
Rscript -e 'renv::restore()'
Rscript -e 'shiny::runApp("app", port = 3838, launch.browser = TRUE)'
```

If you prefer not to use renv, install the direct dependencies and start the
app the same way:

```r
install.packages(c(
  "shiny", "bslib", "DT", "ggplot2", "dplyr",
  "jsonlite", "plotly", "glmnet", "nnet", "digest", "sass"
))
shiny::runApp("app", port = 3838)
```

The first start loads the expression matrix and model bundles, which takes
roughly 15–30 seconds on a laptop.

## Repository layout

```
app/
  app.R, global.R        entry point and start-up checks
  R/                     modules, loaders, scoring, validation
  data/                  runtime data pack (RDS + gzipped CSV exports)
  models/                frozen model bundles, feature lists, model cards
  www/                   CSS, JavaScript, and image assets
  examples/              example inputs and upload templates
  renv.lock              pinned R package versions
README.md
LICENSE
```

## Data notes

- The expression matrix is stored xz-compressed so the repository stays within
  hosting size limits. `readRDS()` reads it transparently.
- `app/data/pack_manifest.json` records the size and SHA-256 of every runtime
  file. The Downloads page reads its size fields.
- Uploads are capped at 32 MB. A CSV must use `gene_XX` column names and the
  same log2 scale as the training data; the app validates both before scoring.

## License

The application code is released under the MIT License; see `LICENSE`. The
bundled expression data derive from public TCGA data distributed through the
UCI Machine Learning Repository. Consult the source dataset's terms before
redistributing the data on its own.
