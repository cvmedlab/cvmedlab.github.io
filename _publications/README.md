# Publication updates

The December 2026 review covered 157 PubMed IDs from the [NCBI bibliography](https://www.ncbi.nlm.nih.gov/myncbi/steven.smith.4/bibliography/public/) and eight search additions. The 140 approved PMIDs in `baseline.txt` include collaborative work and remain eligible regardless of author matching. The 25 PMIDs in `excluded.txt` take precedence over both the baseline and future searches. Only explicit exclusions bypass the missing-record check. Each file contains one PMID per line.

Every Monday at 05:37 UTC, the main-branch workflow searches PubMed for additional papers. It checks ORCID or the author’s own name and University of Florida affiliation. Results depend on indexing and author metadata. A project paper without Smith on the author list may appear only on its project page. Those pages retain their curated selections.

The workflow needs GitHub Actions and permission to write the publication-data branch. Run Refresh PubMed publications from Actions on main for an immediate refresh. It publishes only publications.json, without rebuilding Quarto or accessing local research data. The site loads the bundled list and uses the public data branch if newer. Incomplete retrievals or missing previous records fail the job without replacing the previous file. Review Actions failures for indexing changes or merged PMIDs.

To regenerate the bundled fallback, run `python3 _publications/refresh.py assets/cvmedlab/publications.json` from the project root. No API key or extra Python dependencies are required.

## Supplemental articles

The small `supplements` list in `assets/cvmedlab/publications.js` holds published articles with a DOI and no PMID. Add a title, author list, journal, year and bare DOI there. The homepage and publication list merge these entries with either PubMed feed at display time. Matching DOIs favor the PubMed record. The JSON remains PubMed-only, so weekly updates require no extra service or changes to the exclusion rules.
