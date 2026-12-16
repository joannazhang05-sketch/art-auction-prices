# What Drives Contemporary Art Auction Prices?

An applied regression analysis of **34,200 contemporary art auction sales (1996–2012)**. It estimates how artwork size, artist prestige, and the 2008 financial crisis relate to inflation-adjusted sale prices.

This was a group final project for **Stat 139 (Linear Models), Harvard University, Fall 2026**. The full paper is in [`art_auction_paper.pdf`](art_auction_paper.pdf). Its R Markdown source is [`art_auction.Rmd`](art_auction.Rmd), and [`analysis.R`](analysis.R) is the same analysis as a plain R script.

## Research question

To what degree are artwork, artist, and market characteristics associated with contemporary art auction prices, holding other factors constant? How did these relationships change around the 2008 financial crisis?

## Key findings

- **Size (H1).** Larger works sell for more. A 1% increase in size is associated with about a 0.39% higher inflation-adjusted price (95% CI 0.379–0.399). This holds under every approach to repeated sales.
- **Artist prestige (H2).** Awards, education, exhibitions, and acquisitions are jointly associated with price (nested F = 254.96, p < 0.0001; artist-clustered F = 8.03, p < 0.0001). Acquisitions of an artist's work by public institutions are the most consistent positive signal.
- **2008 crisis (H3).** There is no evidence that the price premium for award-winning artists grew after 2008. The estimate is slightly negative and is significant only under ordinary least squares, which ignores repeated sales by the same artist. Prices overall fell about 27% below trend in 2009 and about 20% below in 2010–2012.
- **Genre (H4).** The size–price relationship is weaker for prints, sculpture, paintings, and other works than for photographs.

## Methods

- **Data preparation:** collapsing one-hot dummy columns into factors, CPI-U inflation adjustment to 2012 dollars, and log transforms (`log`, `log1p`) for skewed prices, sizes, and counts.
- **Models:** a baseline multiple regression and nested extended models (market controls → prestige measures → interactions). Hypotheses are tested with t-tests and nested F-tests.
- **Diagnostics:** residual and Q-Q plots, Breusch–Pagan test, generalized VIFs, and checks of residual curvature with squared terms and previous sale prices.
- **Repeated sales by the same artist:** the data have no artist identifier, so approximate artist groups are reconstructed from characteristics that never change for an artist. They are used for:
  - cluster-robust standard errors
  - a random intercept (mixed) model
  - artist fixed effects
  - a 500-draw cluster bootstrap
- **Robustness:** a three-period split of the post-2008 period (2008 and earlier, 2009, 2010–2012).

Tools: R (`lm`, `sandwich`, `lmtest`, `lme4`, `lmerTest`, `car`, `knitr`).

## My contributions

- Helped choose the topic and find the dataset, and drafted the project proposal.
- Built the variable table, baseline assumption checks, and inflation-adjusted extended models.
- Wrote the H2 and H3 results and the extended model diagnostics.
- Designed the reconstructed artist groups and the repeated-sales sensitivity analysis (clustered SEs, random intercepts, fixed effects, cluster bootstrap).
- Added the post-2008 period split, the residual curvature tests, the abstract, and the code appendix.

## Repository contents

| File | Description |
|---|---|
| `art_auction_paper.pdf` | Final paper |
| `art_auction.Rmd` | R Markdown source that knits the paper |
| `analysis.R` | The same analysis as a standalone R script |
| `data/art_auction.csv` | Auction dataset from Lee et al. (2024) |
| `data/README.md` | Data source and citation |

## How to reproduce

1. Install the packages:
   ```r
   install.packages(c("rmarkdown", "knitr", "sandwich", "lmtest", "lme4", "lmerTest", "car"))
   ```
2. From the repository root, do one of the following:
   - **Knit the paper** (needs a LaTeX installation, e.g. `tinytex::install_tinytex()`):
     ```r
     rmarkdown::render("art_auction.Rmd")
     ```
   - **Run the analysis only:**
     ```bash
     Rscript analysis.R
     ```
     Tables print to the console and figures are saved to `figures.pdf`.

The cluster bootstrap refits the model 1,000 times in total, so a full run takes a few minutes.

## Data source

Lee, K., Park, J., Goree, S., Crandall, D., and Ahn, Y.-Y. (2024). Social signals predict contemporary art prices better than visual features, particularly in emerging markets. *Scientific Reports*, 14, 11615. https://doi.org/10.1038/s41598-024-60957-z
