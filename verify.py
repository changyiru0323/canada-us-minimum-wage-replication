"""Validate the output of one fresh run on a GitHub-hosted runner."""
import csv
import gzip
import hashlib
import json
from pathlib import Path
import subprocess
import xml.etree.ElementTree as ET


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
    require(completion["status"] == "COMPUTED_NUMERIC_CHECKS_PASS" and completion["new_R_estimation"] and completion["analysis_only"] and not completion["local_pdfs"], "Incomplete run")
    require(not (run / "final_paper").exists(), "Unexpected manuscript output")
    integrity = rows(validation / "protected_output_integrity.csv")
    require(len(integrity) == 350 and all(r["unchanged"] == "TRUE" for r in integrity), "Input integrity failed")
    checks = rows(validation / "M1_M5_checks.csv")
    require(len(checks) == 8 and all(r["pass"] == "TRUE" for r in checks), "M1–M5 check failed")
    comparison = rows(run / "models/M1_M5_comparison.csv")
    require(len(comparison) == 80 and len({(r["country"], r["model"], r["year"]) for r in comparison}) == 80, "Unexpected model rows")
    for country in ("Canada", "US"):
        for year in range(2006, 2025):
            path = run / "data/processed/research/data/microdata" / f"{country}_{year}.csv.gz"
            with gzip.open(path, "rb") as stream:
                require(bool(stream.readline() and stream.readline()), str(path))
        for name in (f"{country}_analysis_design.rds", f"{country}_event_flow.csv",
                     f"{country}_extension_events.csv", f"{country}_policy_2005_2024.csv"):
            path = run / "data" / name
            require(path.stat().st_size > 0, str(path))
        for model in range(1, 5):
            for result in ("coefficients", "covariance", "statistics"):
                path = run / "models" / f"{country}_model{model}_{result}.csv"
                require(bool(rows(path)), str(path))
        for name in (f"{country}_statistics_en.csv", f"{country}_variable_definitions_en.csv"):
            path = run / "proposal/appendix/tables" / name
            require(bool(rows(path)), str(path))
    for name in ("Canada_four_models_en", "US_four_models_en", "US_1979_2016_comparison_en",
                 "model_means", "M5_years", "effects_units_and_interpretation"):
        path = run / "tables" / f"{name}.csv"
        require(bool(rows(path)), str(path))
    require(rows(run / "tables/model_means.csv") == [r for r in comparison if r["year"] == "avg04"], "Model table mismatch")
    require(rows(run / "tables/M5_years.csv") == [r for r in comparison if r["year"] != "avg04" and r["model"] == "M5"], "Event table mismatch")
    figures = rows(validation / "figure_manifest.csv")
    require(len(figures) == 147 and len({r["path"] for r in figures}) == 147, "Unexpected figure count")
    table_dir = run / "proposal/appendix/tables"
    table_pages = rows(table_dir / "table_pages.csv")
    require({r["country"] for r in table_pages} == {"Canada", "US"}, "Descriptive tables missing")
    for country in ("Canada", "US"):
        country_pages = [r for r in table_pages if r["country"] == country]
        count = len(country_pages)
        require(sorted(int(r["part"]) for r in country_pages) == list(range(1, count + 1))
                and all(int(r["parts"]) == count for r in country_pages), f"Incomplete {country} table pages")
    paths = []
    for entry in figures:
        path = Path(entry["path"])
        data = path.read_bytes()
        require(len(data) == int(entry["bytes"]) and hashlib.sha256(data).hexdigest() == entry["sha256"], str(path))
        paths.append(path)
    paths.extend(table_dir / "figures" / (r["file"] + ext) for r in table_pages for ext in (".svg", ".png", ".pdf"))
    require(len(set(paths)) == 147 + 3 * len(table_pages), "Missing or duplicate output images")
    for path in paths:
        data = path.read_bytes()
        if path.suffix == ".svg":
            ET.fromstring(data)
        elif path.suffix == ".png":
            require(data.startswith(b"\x89PNG\r\n\x1a\n") and data.endswith(b"IEND\xaeB\x60\x82"), str(path))
        elif path.suffix == ".pdf":
            check_pdf(path)
        else:
            raise SystemExit(str(path))
    print(f"PASS: 350 inputs, 38 annual datasets, historical benchmark, 80 M1–M5 rows, tables, 147 figures and {3 * len(table_pages)} table images.")


if __name__ == "__main__":
    main()
