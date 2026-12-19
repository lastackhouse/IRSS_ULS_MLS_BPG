# IRSS ULS & MLS Best Practices (DJI M400 + Zenmuse L3, FARO Orbis Premium)

A bookdown (GitBook) guide, built in R. Its layout follows
[GenomeBC_BPG](https://owaite.github.io/GenomeBC_BPG/).

## Repository layout

| Path | Content |
|---|---|
| `index.Rmd` and the chapter `.Rmd` files (`00*`, `U*` = ULS, `M*` = MLS, `X*` = shared) | Chapters, in the order listed in `_bookdown.yml` |
| `_bookdown.yml`, `_output.yml`, `style.css` | Book configuration and styling (gitbook, callout boxes) |
| `Photos_and_figures/` | Your photos and screenshots (add `cover.png` for a cover image) |
| `Scripts/` | Standalone R and shell scripts extracted from the processing chapters |
| `Example_Documents/` | Field log, processing log, QA and campaign plan templates |
| `docs/` | The rendered website (served by GitHub Pages) |
