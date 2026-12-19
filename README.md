# IRSS ULS & MLS Best Practices (DJI M400 + Zenmuse L3, FARO Orbis Premium)

A bookdown (GitBook) guide, built in R. Its layout follows
[GenomeBC_BPG](https://owaite.github.io/GenomeBC_BPG/).

## Repository layout

| Path | Content |
|---|---|
| `index.Rmd`, `0*_*.Rmd`, `1*_*.Rmd` | Chapters, in the order listed in `_bookdown.yml` |
| `_bookdown.yml`, `_output.yml`, `style.css` | Book configuration and styling (gitbook, callout boxes) |
| `Photos_and_figures/` | Your photos and screenshots (add `cover.png` for a cover image) |
| `Scripts/` | Standalone R and shell scripts extracted from the processing chapters |
| `Example_Documents/` | Field log, processing log, QA and campaign plan templates |
| `docs/` | The rendered website (served by GitHub Pages) |

## Build

```r
install.packages(c("bookdown", "knitr", "rmarkdown"))
bookdown::render_book("index.Rmd")
browseURL("docs/index.html")
```

## Publish on GitHub Pages

1. Push the repository to GitHub.
2. In **Settings → Pages**, set *Source* to **Deploy from a branch**, branch `main`, folder `/docs`.
3. Replace `YOUR-USERNAME/YOUR-REPO` in `_bookdown.yml` and `index.Rmd` with your repository.

## Before publishing

- Add authors, acknowledgements and a citation to `index.Rmd` if wanted
- Add your GitHub repository to `_bookdown.yml` (`edit`/`view`) to enable edit links

## About the FAQ content

Part I includes the IRSS *M400 and L3 Working Document & FAQ* as written, in boxes styled `.rmdfaq`.
The figures in `Photos_and_figures/faq_*.png` come from that document, and most are taken from DJI manuals.
Check their licensing before making the repository public.
