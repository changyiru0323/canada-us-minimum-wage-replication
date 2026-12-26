"""Download and validate the complete replication package using Python 3.11+."""
import csv
import hashlib
import io
import json
from pathlib import Path
import shutil
import tempfile
from urllib.request import urlopen
from zipfile import ZipFile

BASE = "https://github.com/changyiru0323/canada-us-minimum-wage-replication/releases/download/replication-2026-12-26/"
ROOT = Path(__file__).resolve().parent


def download(archive):
    parts = json.loads((ROOT / "release-manifest.json").read_text(encoding="utf-8"))
    for part in parts:
        print("Downloading", part["file"], flush=True)
        digest = hashlib.sha256()
        size = 0
        with urlopen(BASE + part["file"], timeout=120) as response:
            while chunk := response.read(1024 * 1024):
                archive.write(chunk)
                digest.update(chunk)
                size += len(chunk)
        if size != part["bytes"] or digest.hexdigest() != part["sha256"]:
            raise ValueError("Invalid release asset: " + part["file"])
    archive.seek(0)


def extract(archive, destination):
    inputs = "code/validation/inputs.csv"
    with ZipFile(archive) as z:
        manifest = z.read(inputs)
        if hashlib.sha256(manifest).hexdigest() != "99d807297fdcc6ec9e6fa2df6836c2e8768330137f9e1b6bb6bf3e5da93aeeb5":
            raise ValueError("Unexpected input manifest")
        expected = {r["file"]: r["sha256"] for r in csv.DictReader(io.StringIO(manifest.decode()))}
        if len(expected) != 350 or len(set(z.namelist())) != len(z.namelist()):
            raise ValueError("Unexpected archive contents")
        if hashlib.sha256(z.read("code/replicate.R")).hexdigest() != "ec171b203d9f507e296747426df14724ff1e4c221731a8c459b724726e300ed5":
            raise ValueError("Unexpected analysis script")
        if not expected.keys() <= set(z.namelist()):
            raise ValueError("Missing inputs")
        for name in z.namelist():
            target = destination / name
            if not target.resolve().is_relative_to(destination.resolve()):
                raise ValueError("Invalid archive path")
            target.parent.mkdir(parents=True, exist_ok=True)
            with z.open(name) as source, target.open("xb") as output:
                shutil.copyfileobj(source, output)
            if name in expected:
                with target.open("rb") as source:
                    if hashlib.file_digest(source, "sha256").hexdigest() != expected[name]:
                        raise ValueError("Input mismatch: " + name)


def main():
    destination = ROOT / "replication"
    if destination.exists():
        raise FileExistsError(destination)
    with tempfile.TemporaryDirectory(dir=ROOT) as work:
        with tempfile.TemporaryFile(dir=work) as archive:
            download(archive)
            staging = Path(work) / "package"
            extract(archive, staging)
            staging.rename(destination)
    print("Verified 350 inputs. In replication/, run Rscript --vanilla code/replicate.R")


if __name__ == "__main__":
    main()
