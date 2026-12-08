"""Repository-relative paths. Everything the pipeline writes lives under data/."""

from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data"
RAW = DATA / "raw"  # untouched downloads from boe.es
PROCESSED = DATA / "processed"  # apartados, extractions, ocr outputs
GOLD = DATA / "gold"  # hand annotations (silver until lawyer-validated)
CACHE = DATA / "cache"  # LLM response cache, keyed by request hash
REPORTS = DATA / "reports"  # eval outputs

for _p in (RAW, PROCESSED, GOLD, CACHE, REPORTS):
    _p.mkdir(parents=True, exist_ok=True)
