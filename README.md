# Digital Screen Exposure and Sleep Quality among University Students

CTIS 365 term project (Bilkent University, Fall 2026) by **Özüm Beril Kılıç, Tunahan Akkuş and Gülnihal Aydoğdu**.

We analyzed an open survey of 105 university students in R to see whether screen use before bed goes together with poorer sleep.

![Graphical abstract](Graphical_abstract.png)

## Key findings
- Among students who strongly agreed that they use their device until close to bedtime, **77%** reported waking up tired. In the neutral group the share was **9%**.
- Every screen-exposure item was positively correlated with the two sleep items. This includes the five items that describe only a behavior and do not mention sleep (Spearman ρ = 0.19 to 0.51); all of them except DSE5–SQ2 exceed the critical value of 0.195 (two-tailed, α = .05). Without the 13 identical rows in the data, all correlations stay positive, but the weakest behavior-only ones are no longer clearly significant.
- Poor sleep was also related to lower learning focus.
- These results show associations, not causation.

## Repository contents
| Path | Contents |
|---|---|
| `CTIS365_Final_Report.pdf` | Final report (IEEE conference format, 5 pages) |
| `LaTeX/` | LaTeX source of the report, `IEEEtran.cls` and the figures (PDF) |
| `CTIS365_Final.R` | R script for data cleaning, statistics, all figures and the graphical abstract |
| `Research M Project - Calon Crazy Rich (Responses).xlsx` | Original dataset |
| `Final_outputs/` | Outputs of the R script: tables (CSV) and figures (PNG and PDF) |

## How to run
1. Open `CTIS365_Final.Rproj` in RStudio.
2. Open `CTIS365_Final.R` and click **Source**. The Excel file must be in the same folder.
3. Required packages: `readxl`, `plyr`, `tidyr`, `ggplot2`. Install them once with `install.packages(c("readxl", "plyr", "tidyr", "ggplot2"))`.

To build the report, compile `LaTeX/CTIS365_Final_Report.tex` with pdflatex twice, or upload the `LaTeX` folder to Overleaf.

## Data
The dataset was published by D. Setiawan, C. A. Z. Suhendri, C. A. Richards and I W. G. Perdana as "Digital Screen Exposure, Sleep Quality, and Learning Focus among University Students" (Zenodo, 2026), [doi:10.5281/zenodo.21152421](https://doi.org/10.5281/zenodo.21152421). It is used under its Creative Commons Attribution 4.0 license.
