# Health News in Twitter

*Practical Application of Data Mining and Knowledge Discovery in R*

Meryem Ben Yahia

Submitted May 6, 2024

[Paper (PDF)](reports/health-news-2014.pdf) · [R notebook](<Project notebook.ipynb>)

The 2014 study uses 25,769 tweets from 12 health-news outlets, selected from 63,326 records in the pinned Twitter archive. Ebola mentions peaked in October at 48.6% of sampled tweets, or 35.6% with equal weight per active outlet.

![Monthly Ebola mention rates for pooled tweets and equally weighted outlets](Figures/ebola-mentions.png)

## Reproduce the analysis

The analysis was run with R 4.1.2. Install `Matrix`, `clue`, `digest`, `slam`, `tm`, and `topicmodels` in your R environment, then run these commands from the repository root.

```sh
Rscript tests/run.R
Rscript scripts/run.R
Rscript tests/results.R
```

The first run downloads and checks the 16 source files. Later runs use the verified `.cache/` copies. The full model grid fits 20 models and writes the result tables to `results/`. The saved figures are available in PNG and PDF.

On Debian/Ubuntu, building R packages from source may require `build-essential`, `gfortran`, and `libgsl-dev`. To run the notebook, install `IRkernel`, register the R kernel (`Rscript -e 'IRkernel::installspec()'`), and open the notebook from the repository root. Set `refit <- TRUE` to fit the models in the notebook.

## Figures and data

The [figure index](Figures/README.md) links the report's figures to their source images. The main text includes the model diagnostics, Ebola mention trends, and outlet profiles. The appendix contains the full-archive counts and supplementary coverage plots.

The [data provenance](data/README.md) documents the source archive. The [outlet logo credits](Figures/logos/README.md) identify the publisher marks used in the figures.
