# What explains U.S. natural gas prices?

STAT 02311 final project. The [rendered website](docs/index.html) opens locally in a web browser. The source is in `index.qmd`, with data preparation and model fits in `analysis.R`.

## Render locally

Install Quarto and R, then install the R packages `rmarkdown`, `knitr`, and `ggplot2`. From the project directory run `quarto render` to rebuild the site or `quarto preview` to serve it locally while editing. The input CSV is included.

## Publish when ready

Push the project, including `docs/`, to a public GitHub repository. In its **Settings → Pages**, choose **Deploy from a branch**, then select the default branch and `/docs`. GitHub shows the public URL after deployment. [Quarto’s GitHub Pages instructions](https://quarto.org/docs/publishing/github-pages.html)
