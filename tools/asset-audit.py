"""Check bundled source hashes, PNGs and complete licence records without dependencies.

Offline by default. --online also compares the recorded upstream SVG bytes.
This verifies provenance and notice completeness, not CRAN acceptance or trademarks.
"""
import argparse
import csv
import hashlib
import json
from pathlib import Path
import struct
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parent.parent
LICENSES = {
    "MIT": "MIT-Devicon.txt", "LAL-1.3": "LAL-1.3.txt",
    "CC-BY-SA-4.0": "CC-BY-SA-4.0.txt", "CC-BY-SA-2.5": "CC-BY-SA-2.5.txt",
    "CC-BY-4.0": "CC-BY-4.0.txt", "Lua-logo": "Lua-logo.txt",
}


def audit(online=False):
    icons = ROOT / "inst/icons"
    rows = list(csv.DictReader((icons / "catalog.csv").open()))
    assert rows and len({r["name"] for r in rows}) == len(rows)
    result = []
    for row in rows:
        name = row["name"]
        source = icons / "svg" / (name + ".svg")
        png = icons / "png" / (name + ".png")
        assert hashlib.sha256(source.read_bytes()).hexdigest() == row["sha256"], name
        assert row["attribution"] and row["source"].startswith("https://"), name
        licences = [part.strip() for part in row["license"].split(";")]
        for licence in licences:
            notice = icons / "licenses" / LICENSES[licence]
            assert notice.stat().st_size > 100, str(notice)
        raw = png.read_bytes()
        assert raw[:8] == b"\x89PNG\r\n\x1a\n", name
        assert struct.unpack(">II", raw[16:24]) == (1024, 1024), name
        assert raw[25] == 6, "Expected an RGBA PNG: " + name
        if online:
            with urlopen(Request(row["source"], headers={"User-Agent": "BenchPlot-release-audit"}), timeout=30) as response:
                digest = hashlib.sha256(response.read()).hexdigest()
            assert digest == row["sha256"], "Upstream source differs: " + name
        review = []
        if "Lua-logo" in licences:
            review.append("Custom terms limit modifications; resolve CRAN acceptability before submission")
        if "LAL-1.3" in licences or "CC-BY-SA-2.5" in licences:
            review.append("Licence/version absent from R license.db; retain full terms and flag for CRAN review")
        result.append(dict(name=name, source=row["source"], svg_sha256=row["sha256"],
                           png_sha256=hashlib.sha256(raw).hexdigest(), licences=licences,
                           upstream_verified=online, cran_review=review))
    assert (icons / "scripts/render-png.R").is_file()
    assert (icons / "NOTICE").is_file() and (ROOT / "inst/COPYRIGHT").is_file()
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--online", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    records = audit(args.online)
    if args.output:
        args.output.write_text(json.dumps(records, indent=2) + "\n")
    print(f"Verified {len(records)} icon sources, RGBA PNG headers, attribution and licence files.")
    for record in records:
        for note in record["cran_review"]:
            print(f"CRAN review ({record['name']}): {note}")
