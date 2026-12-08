# PMA 2C: time series momentum in U.S. industries

Is the profit of time series momentum (TSMOM) evidence that past returns predict future returns? We apply Moskowitz, Ooi and Pedersen (2012) and Huang, Li, Wang and Zhou (2020) to the 17 Fama-French industry portfolios, 07/1926 - 09/2026 (strategy returns from 08/1927).

Portfolio Management Applications, WU Vienna, winter term 2026/27. Topic 2 (dynamic strategies): upload Dec 10, presentation Dec 11, 2026.

## Quick start

```
Rscript main.R                                            # all results, tables and charts -> output/ (about 70 s)
cd slides && pdflatex slides.tex && pdflatex slides.tex   # the deck -> slides/slides.pdf
```

`main.R` installs missing CRAN packages itself and needs only `2026wt_2C.RData` (instructor file) next to it. The deck reads its tables and charts from `output/`. That folder is not in the repo, so run `main.R` once before compiling.

## Files

| Path | What |
|---|---|
| `main.R` | the whole analysis: data check, EWMA volatility, strategies 1-4, tasks 1-6, check values from the papers, simulation check, tables, charts |
| `2026wt_2C.RData` | instructor data (Ken French, CRSP 202609): `IND.M`, `IND.D`, `FF.M`, `FF.D`. Do not rename. |
| `slides/slides.tex`, `slides/slides.pdf` | the presentation (WU layout), backup slides A1-A8 |
| `slides/slides_new.tex`, `slides/slides_new.pdf` | new visual version of the deck (icon cards, stat tiles, agenda), backup slides A1-A10; build with `pdflatex slides_new.tex` twice in `slides/` |
| `slides/icons/` | white icons (Font Awesome 4.7) used by `slides_new.tex` |
| `2C_time_series_momentum.pdf` | the task description |
| `papers need it/` | the two papers: MOP (SSRN version, Sept 2011; table numbers on the slides follow it) and HLWZ (JFE 2020) |
| `Update.md` | what changed on 8 Dec 2026 and why (read this first) |
| `slides/wu_logo.png`, `slides/wu_accreditation.png` | logos the WU layout needs to compile |

## Submission (upload Dec 10)

1. `slides/slides.pdf`
2. `main.R`
3. `2026wt_2C.RData` (instructor data, kept next to `main.R` so it runs without path edits)
