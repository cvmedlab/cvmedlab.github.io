"""Build the public list from PubMed using only the Python standard library."""
import json
import re
import sys
import time
from datetime import date
from pathlib import Path
from urllib.parse import urlencode
from urllib.request import urlopen
import xml.etree.ElementTree as ET

ORCID = "0000-0002-0201-839X"
QUERY = (f"{ORCID}[auid] OR (Smith SM[au] AND (Florida[ad] OR Gainesville[ad]) "
         "AND 2014:3000[dp])")
BASE = Path(__file__).with_name("baseline.txt")


def request(endpoint, **params):
    url = "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/" + endpoint + ".fcgi?"
    url += urlencode(dict(db="pubmed", **params))
    for delay in (0.5, 3, 10):
        time.sleep(delay)
        try:
            with urlopen(url, timeout=60) as stream:
                return stream.read()
        except OSError:
            if delay == 10:
                raise


def text(node, path):
    child = node.find(path)
    return " ".join("".join(child.itertext()).split()) if child is not None else ""


def matches(author):
    ids = [x.text.strip().split("/")[-1] for x in author.findall("Identifier")
           if x.get("Source", "").lower() == "orcid" and x.text]
    if ids:
        return ORCID in ids
    if text(author, "LastName") != "Smith" or not re.fullmatch(
            r"Steve[n]? M\.?", text(author, "ForeName")):
        return False
    for node in author.findall("AffiliationInfo/Affiliation"):
        aff = " ".join(node.itertext()).lower()
        if "university of florida" in aff and any(t in aff for t in (
            "pharmaceutical outcomes", "college of pharmacy", "cardiovascular medicine",
            "division of cardiology", "pharmacotherapy and translational research")):
            return True
    return False


def parse(record, baseline):
    pmid = text(record, "MedlineCitation/PMID")
    article = record.find("MedlineCitation/Article")
    authors = article.findall("AuthorList/Author")
    if pmid not in baseline and not any(matches(a) for a in authors):
        return None
    names = [(text(a, "LastName") + " " + text(a, "Initials")).strip()
             or text(a, "CollectiveName") for a in authors]
    issue = article.find("Journal/JournalIssue/PubDate")
    year = re.search(r"(?:19|20)\d{2}", text(issue, "Year") or text(issue, "MedlineDate")
                     or text(article, "ArticleDate/Year"))
    row = dict(id=pmid, title=text(article, "ArticleTitle") or text(article, "VernacularTitle"),
               authors=[n for n in names if n], journal=text(article, "Journal/ISOAbbreviation")
               or text(article, "Journal/Title"), year=int(year.group()),
               doi=text(record, 'PubmedData/ArticleIdList/ArticleId[@IdType="doi"]'))
    if not all(row[k] for k in ("id", "title", "journal", "authors")):
        raise ValueError("Incomplete citation " + pmid)
    return row


def build(excluded):
    baseline = set(BASE.read_text().split())
    results = json.loads(request("esearch", term=QUERY, retmode="json", retmax=2000))["esearchresult"]
    if len(results["idlist"]) != int(results["count"]) or len(results["idlist"]) < 100:
        raise ValueError("Incomplete PubMed search")
    ids = sorted((baseline | set(results["idlist"])) - excluded, key=int, reverse=True)
    rows = []
    for start in range(0, len(ids), 40):
        batch = ids[start:start + 40]
        root = ET.fromstring(request("efetch", id=",".join(batch), retmode="xml"))
        records = root.findall("PubmedArticle")
        if {text(r, "MedlineCitation/PMID") for r in records} != set(batch):
            raise ValueError("Partial PubMed batch")
        for r in records:
            row = parse(r, baseline)
            if row:
                rows.append(row)
    if len({r["id"] for r in rows}) != len(rows):
        raise ValueError("Duplicate records")
    rows.sort(key=lambda r: (r["year"], int(r["id"])), reverse=True)
    return rows


if __name__ == "__main__":
    target = Path(sys.argv[1])
    previous = json.loads(target.read_text()) if target.exists() else {"papers": []}
    excluded = set(BASE.with_name("excluded.txt").read_text().split())
    rows = build(excluded)
    expected = {r["id"] for r in previous["papers"]} - excluded
    if not expected <= {r["id"] for r in rows}:
        raise ValueError("Records disappeared. Review before replacing the last complete list.")
    if rows != previous["papers"]:
        target.write_text(json.dumps(dict(updated=str(date.today()), papers=rows),
                                     ensure_ascii=False, indent=1) + "\n")
    print(len(rows), "publications")
