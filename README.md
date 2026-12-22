# CVmedLab

Source for [the Cardiovascular Medications Lab website](https://cvmedlab.org/).

## Routine edits

1. Start on `main` with `git pull --ff-only`. Use a separate branch for work in progress.
2. Edit the Quarto source and run `quarto preview` from the repository root.
3. Stage the files you changed by name, including new images. Check `git diff --cached --stat` before committing.
4. Push to `main` to publish. Follow [Build and publish CVmedLab](https://github.com/cvmedlab/cvmedlab.github.io/actions/workflows/homepage-preview.yml) until both build and deploy succeed.

Quarto writes local output to `docs/`. Git ignores that directory. GitHub Pages deploys a fresh build from Actions. Keep the root `CNAME` and the two Word downloads under `labdocs/output/` in version control.

## News

In RStudio, from the project root, run

```r
source("scripts/new_post.R")
new_post("Your headline", category = "honors")
```

Replace the description and body, add any photo, then remove `draft: true` when ready. Preview the listing and article. Stage the new post folder. Draft source pushed to this public repository is visible on GitHub.

## R pages

Quarto reuses results in `_freeze/`. If you edit a page with R chunks, run `quarto render` from the project root on a machine with the required R packages and [local inputs](_local-data/README.md). Review the regenerated tables, figures, and frozen results for accuracy and confidentiality. Commit the reviewed results alongside the source. Keep private inputs out of Git.

## Publications

[Refresh PubMed publications](https://github.com/cvmedlab/cvmedlab.github.io/actions/workflows/publications.yml) checks for updates on Mondays at 05:37 UTC, on changes to the refresh workflow or `_publications/` on `main`, and on manual runs. It publishes validated data to `publication-data`. The homepage and Publications page also have a bundled fallback. Project pages have curated lists.
