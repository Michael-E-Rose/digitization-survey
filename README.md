# Code and Data of the Survey on Knowledge about Norms concerning Digital Transformation

This repository contains the replication code for four studies based on a survey conducted in October 2024 on German respondents' knowledge about norms related to digital transformation. The survey data (`input/mpi-digital.sav`) was collected by GfK/NielsenIQ.

It provides the data for these publications:

- "[Digital Consumer Law, Competition and the (Un-)Informed Consumer: Evidence from a Survey among German Consumers](https://kluwerlawonline.com/journalarticle/Journal+of+European+Consumer+and+Market+Law/14.4/EuCML2025027)" (with Jörg Hoffmann and Dietmar Harhoff), **Journal of European Consumer and Market Law** 14(4), 2025
- "[Digitalization and Signatures: Evidence from a Survey among German Citizens](https://www.emerald.com/tg/article-abstract/doi/10.1108/TG-06-2025-0168/1334457/Digitalization-and-signatures-evidence-from-a)" (with Jörg Hoffmann and Dietmar Harhoff), **Transforming Government: People, Process and Policy** 1–16, 2026 (DOI: 10.1108/TG-06-2025-0168)
- "[Wer hat die elektronische Ausweisfunktion aktiviert?](https://www.wirtschaftsdienst.eu/inhalt/jahr/2025/heft/7/beitrag/wer-hat-die-elektronische-ausweisfunktion-aktiviert.html)" (with Jörg Hoffmann and Dietmar Harhoff), *Wirtschaftsdienst* (Germany) 105(7), 2025
- "[Unwissende Bürger, uninformierte Verbraucher: Wenn digitale Vereinfachungen ins Leere laufen](https://www.ifo.de/publikationen/2025/aufsatz-zeitschrift/unwissende-buerger-uninformierte-verbraucher)" (with Jörg Hoffmann and Dietmar Harhoff), *ifo Schnelldienst* (Germany) 78(08), 2025

## Repository Structure

```
digitization-survey/
├── config.toml                    # Directory paths used by all scripts
├── input/
│   └── mpi-digital.sav            # Survey data (SPSS format, October 2024)
├── intermediary/
│   ├── utils.R                    # Shared helper functions
│   └── translations.csv           # German-to-English variable name mappings
└── output/
    ├── figures/                   # Generated plots (PDF/EPS)
    ├── tables/                    # Generated regression tables (LaTeX)
    └── statistics/                # LaTeX commands with key numbers
```

## Studies

Each R script corresponds to one study:

| Script | Study |
|--------|-------|
| `_1_analyze_digitization.R` | Digital Consumer Law, Competition and the (Un-)Informed Consumer: Evidence from a Survey among German Consumers |
| `_2_analyze_competition.R` | Digitalization and Signatures: Evidence from a Survey among German Citizens |
| `_3_analyze_ID_card.R` | Wer hat die elektronische Ausweisfunktion aktiviert? |

All scripts read from the same survey data file and write outputs to `output/`.

## Replication

### Requirements

R >= 4.5.2. All package dependencies are managed via [renv](https://rstudio.github.io/renv/). To restore the exact package versions used:

```r
renv::restore()
```

### Running the Scripts

Run each script from the repository root:

```r
source("_1_analyze_digitization.R")
source("_2_analyze_competition.R")
source("_3_analyze_ID_card.R")
```

All output paths are defined in `config.toml`. Each script is self-contained and can be run independently. All three scripts source `intermediary/utils.R` automatically.

After running the scripts, navigate to `output/statistics/` and run the aggregation script to compile all inline statistics into a single LaTeX file:

```bash
bash output/statistics/_aggregate.sh
```

This produces `output/statistics/numbers.tex`, which can be included in a LaTeX manuscript via `\input{numbers.tex}`.

## Output

Each script produces:

- **Bar plots** of weighted response distributions (German and English versions)
- **Coefficient plots** comparing OLS estimates across subsamples (all respondents vs. employed only)
- **LaTeX regression tables** with OLS and logit models

`_3_analyze_ID_card.R` additionally produces a **geographic heat map** of eID activation rates by German federal state.

## License

MIT License. See `LICENSE` for details.
