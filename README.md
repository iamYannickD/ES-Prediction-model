# ES Prediction Model

R scripts that flag environmental surveillance (ES) sites in the WHO African Region whose samples take too long to reach the polio laboratory.

The model looks at the time between sample **collection** and **receipt at the laboratory** for every active ES site. Sites that take more than a set threshold (3 days by default) are flagged, so that teams can act on transport and shipment problems before results are delayed.

## What it produces

- A **map** of ES sites coloured by the time their samples take to reach the lab
- A **table** of sites with their predicted mean time and the error
- Predictions for the **next 1 month** and the **next 3 months**
- Country charts of median days to lab and of the EV detection rate (`model_4.R`)

## Scripts

| Script | What it does |
| --- | --- |
| `scripts/model_1.R` | First model on Nigeria: time-to-lab classes (< 3, 3–5, 5–10, > 10 days), ridge plots by province, tile chart of the slowest sites, map of sites |
| `scripts/model_2.R` | Same approach with 2016–2018 data added to the history |
| `scripts/model_3.R` | Reads ES data year by year from the ES repository links and the site masterlist |
| `scripts/model_4.R` | Country run (set `cntry`, e.g. `"MADAGASCAR"`): median days to lab and global EV rate, saved as PNG to `data/outputs/` |

## Time-to-lab classes

| Class | Days from collection to lab |
| --- | --- |
| On time | ≤ 3 |
| Delayed | > 3 and ≤ 5 |
| Late | > 5 and ≤ 10 |
| Very late | > 10 |

## Requirements

- R (4.1 or later, for the native pipe `|>`)
- Packages, loaded with `pacman`: `tidyverse`, `sf`, `ggrepel`, `officer`, `ggridges`

```r
install.packages("pacman")
pacman::p_load(tidyverse, sf, ggrepel, officer, ggridges)
```

## Data

The data are **not** stored in this repository. The scripts expect a `data/` folder next to `scripts/`:

```
data/
├── polio_data.rds              # polio data extract (ES data and admin boundaries)
├── polio_data.2016.2018.rds    # historical extract (model_2.R)
├── link/access.txt             # column `lien`: links to the ES site masterlist and yearly ES data
└── outputs/                    # charts written by model_4.R
```

## How to run

1. Open `es_prediction_model.Rproj` in RStudio.
2. Put the data files in `data/` as shown above.
3. Set the working directory to `scripts/` (paths are relative, e.g. `../data/`).
4. Run a script, for example `source("model_4.R")` after setting `cntry`.

## Licence

MIT – see [LICENSE](LICENSE).
