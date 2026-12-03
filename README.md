# Spatial Geography Lab

Website of the Spatial Geography Lab, Department of Geography, Ravenshaw University, Cuttack.

**Live site:** https://spatialgeography.github.io/

Built with [Quarto](https://quarto.org). Pushing to `main` builds and publishes the site with GitHub Actions
(`.github/workflows/publish.yml`; Settings → Pages → Source: GitHub Actions).

## Editing

Most content lives in YAML files — edit them, no HTML needed:

| File | What it holds |
|---|---|
| `data/members.yml` | Current members (avatar shown when there is no photo) |
| `data/alumni.yml` | Alumni |
| `data/publications.yml` | Publications (figures in `images/papers/`) |
| `data/news.yml` | News, awards, events, fieldwork |
| `data/photos.yml` | Photos (files in `images/memories/`) |
| `data/quotes.yml` | Short quotes on the Join page |
| `stories/*.qmd` | First-person stories |
| `handbook/*.qmd` | Lab handbook |

Page text is in `index.qmd`, `research.qmd`, `people.qmd`, `teaching.qmd`, `join.qmd`.

**Placeholders:** names such as "Research Scholar 1" and any text in `[square brackets]` are placeholders to replace.
To find them all: `grep -rn "\[" --include=*.qmd --include=*.yml .`

## Preview locally

```
quarto preview
```

## Design

Layout adapted from [sustainability-lab.github.io](https://github.com/sustainability-lab/sustainability-lab.github.io) (CC0).
Colours and fonts follow [pulakeshpradhan.github.io](https://pulakeshpradhan.github.io): teal `#1a5f7a`, green `#219150`, Inter and Outfit.
Theme tokens are in `theme/light.scss` and `theme/dark.scss`; layout rules in `theme/site.scss`.

Content is licensed under [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/).
