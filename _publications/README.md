# Publication updates

The initial list uses the 157 PubMed IDs linked from Steven Smith’s public [NCBI bibliography](https://www.ncbi.nlm.nih.gov/myncbi/steven.smith.4/bibliography/public/) in December 2026. It includes collaborative work. Non-indexed items are available via the external bibliography links.

Every Monday at 05:37 UTC, the main-branch workflow searches PubMed for additional papers. It checks ORCID or the author’s own name and University of Florida affiliation. Results depend on indexing and author metadata. A project paper without Smith on the author list may appear only on its project page. Those pages retain their curated selections.

The workflow needs GitHub Actions and permission to write the publication-data branch. Run Refresh PubMed publications from Actions on main for an immediate refresh. It publishes only publications.json, without rebuilding Quarto or accessing local research data. The site loads the bundled list and uses the public data branch if newer. Incomplete retrievals or missing previous records fail the job without replacing the previous file. Review Actions failures for indexing changes or merged PMIDs.

To regenerate the bundled fallback, run `python3 _publications/refresh.py assets/cvmedlab/publications.json` from the project root. No API key or extra Python dependencies are required.
