# Local inputs for the CVmedLab website

Place authorized local copies of these two files beside this README. Keep the original filenames and use only a workstation approved for the data.

| Input | Used by |
| --- | --- |
| `aim1cohort.rda` (must contain the R object `aim1cohort`) | Both Table 1 tutorials and the OneFlorida+ initial prescribing paper |
| `tfu_visualization.csv` | Cumulative incidence tutorial |

The interactive forest plot uses the CSV already tracked in `labdocs/data/`.

Quarto runs these documents from their own directories. From the repository root, run `quarto preview index.qmd`. To check the inputs individually, use `quarto render` with the path to the relevant document.

Git ignores local inputs. This folder is outside the website output and is not a site resource. Never force-add data files. Check rendered tables, figures, HTML, Word documents and any changes in `docs/` or `_freeze/` before publishing or committing them.
