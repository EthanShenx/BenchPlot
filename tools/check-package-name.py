"""Point-in-time, case-insensitive CRAN/Bioconductor name and reverse-dependency check."""
import argparse
from datetime import datetime, timezone
import gzip
import json
from pathlib import Path
import re
from urllib.request import Request, urlopen

SOURCES = {
    "CRAN current": "https://cran.r-project.org/src/contrib/PACKAGES.gz",
    "CRAN archive": "https://cran.r-project.org/src/contrib/Archive/",
    **{f"Bioconductor {name}": f"https://bioconductor.org/packages/release/{path}/src/contrib/PACKAGES.gz"
       for name, path in {"software": "bioc", "annotation": "data/annotation", "experiment": "data/experiment",
                          "workflows": "workflows", "books": "books"}.items()},
}


def dcf_records(text):
    for block in text.strip().split("\n\n"):
        fields = {}
        key = None
        for line in block.splitlines():
            if line.startswith((" ", "\t")) and key:
                fields[key] += " " + line.strip()
            elif ":" in line:
                key, value = line.split(":", 1)
                fields[key] = value.strip()
        if "Package" in fields:
            yield fields


def check(package):
    result = []
    for name, url in SOURCES.items():
        try:
            with urlopen(Request(url, headers={"User-Agent": "BenchPlot-release-name-check"}), timeout=30) as response:
                raw, resolved = response.read(), response.url
            text = gzip.decompress(raw).decode() if url.endswith(".gz") else raw.decode()
            records = list(dcf_records(text)) if url.endswith(".gz") else []
            names = [r["Package"] for r in records] if records else re.findall(r'href="([^"/]+)/"', text)
            if len(names) < 10:
                raise ValueError("Incomplete repository index")
            matches = [n for n in names if n.casefold() == package.casefold()]
            dependencies = [r["Package"] for r in records if any(
                re.search(r"(?<![\w.])" + re.escape(package) + r"(?![\w.])", r.get(field, ""), re.I)
                for field in ("Depends", "Imports", "LinkingTo", "Suggests", "Enhances"))]
            result.append(dict(repository=name, url=url, resolved_url=resolved, packages=len(names),
                               matches=matches, reverse_dependencies=dependencies, status="checked"))
            print(f"{name}: {len(names)} names; conflicts={matches}; reverse dependencies={dependencies}", flush=True)
        except Exception as error:
            result.append(dict(repository=name, url=url, status="unverified", error=str(error)))
            print(f"{name}: UNVERIFIED ({error})", flush=True)
    return dict(checked_at_utc=datetime.now(timezone.utc).isoformat(), package=package, repositories=result)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", default="BenchPlot")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    report = check(args.package)
    args.output.write_text(json.dumps(report, indent=2) + "\n")
    if any(r["status"] != "checked" or r.get("matches") for r in report["repositories"]):
        raise SystemExit("Name verification incomplete or conflicting; inspect the report.")
