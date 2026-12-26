"""Validate the output of one fresh run on a GitHub-hosted runner."""
import csv
import hashlib
import json
from pathlib import Path
import subprocess
import xml.etree.ElementTree as ET
from zipfile import ZipFile


def require(condition, message):
    if not condition:
        raise SystemExit(message)


def rows(path):
    with path.open(encoding="utf-8-sig", newline="") as stream:
        return list(csv.DictReader(stream))


def check_pdf(path):
    subprocess.run(["pdfinfo", str(path)], check=True, stdout=subprocess.DEVNULL)


def main():
    root = Path("replication")
    run, = (root / "output").glob("*_master")
    validation = run / "validation"
    gate = json.loads((validation / "historical_gate.json").read_text())
    require(gate["status"] == "PASS" and gate["fresh_R_computation"] and gate["extension_allowed"], "Historical gate failed")
    completion = json.loads((validation / "completion.json").read_text())
    require(completion["status"] == "COMPUTED_NUMERIC_CHECKS_PASS" and completion["new_R_estimation"] and completion["local_pdfs"], "Incomplete run")
    integrity = rows(validation / "protected_output_integrity.csv")
    require(len(integrity) == 350 and all(r["unchanged"] == "TRUE" for r in integrity), "Input integrity failed")
    checks = rows(validation / "M1_M5_checks.csv")
    require(len(checks) == 8 and all(r["pass"] == "TRUE" for r in checks), "M1–M5 check failed")
    comparison = rows(run / "models/M1_M5_comparison.csv")
    require(len(comparison) == 80 and len({(r["country"], r["model"], r["year"]) for r in comparison}) == 80, "Unexpected model rows")
    figures = rows(validation / "figure_manifest.csv")
    require(len(figures) == 147 and len({r["path"] for r in figures}) == 147, "Unexpected figure count")
    for entry in figures:
        path = Path(entry["path"])
        data = path.read_bytes()
        require(len(data) == int(entry["bytes"]) and hashlib.sha256(data).hexdigest() == entry["sha256"], str(path))
        if path.suffix == ".svg":
            ET.fromstring(data)
        elif path.suffix == ".png":
            require(data.startswith(b"\x89PNG\r\n\x1a\n") and data.endswith(b"IEND\xaeB\x60\x82"), str(path))
        elif path.suffix == ".pdf":
            check_pdf(path)
        else:
            raise SystemExit(str(path))
    for kind in ["Paper", "Appendix"]:
        stem = run / "final_paper" / (kind + "_EN")
        check_pdf(stem.with_suffix(".pdf"))
        with ZipFile(stem.with_suffix(".zip")) as archive:
            require(archive.testzip() is None and "main.tex" in archive.namelist(), str(stem))
    print("PASS: 350 inputs, historical benchmark, 80 M1–M5 rows, 147 figures, both PDFs and archives.")
    print("Visual review is separate from these automated checks.")


if __name__ == "__main__":
    main()