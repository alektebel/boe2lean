"""Rank open-textured terms by how often they decide the outcome.

For each formalized article with a `Lectura`, sample `Caso`s as in conflicts.py and ask Lean, per
reading bit, in how many cases flipping only that bit changes the legal result (infringed rules +
effects). The ranking picks which terms the case-law layer should cover first.
"""

import json
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from .conflicts import cases, fields, thresholds
from .formalize import FORMAL, LAKE, LEAN

N_CASES = 300


def lectura_bits(code: str) -> list[dict]:
    """Bool fields of `structure Lectura`, in order, with their doc comment (the verbatim phrase)."""
    m = re.search(r"structure Lectura where(.*?)deriving", code, re.S)
    if not m:
        return []
    out = []
    for doc, name in re.findall(r"(?:/--(.*?)-/\s*)?(\w+)\s*:\s*Bool", m.group(1), re.S):
        out.append({"campo": name, "doc": re.sub(r"\s+", " ", doc).strip()})
    return out


def probe(path: Path, tag: str, seed: int = 0) -> list[dict]:
    code = path.read_text()
    bits = lectura_bits(code)
    if not bits:
        return []
    ns = re.search(r"^namespace (\S+)", code, re.M).group(1)
    lits = cases(fields(code), thresholds(code), N_CASES, seed)
    casos = ",\n  ".join(f"({c} : {ns}.Caso)" for c in lits)
    src = (code + f"\n\nopen LexBOE in\n#eval IO.println (sensibilidad {ns}.normas "
           f"(Enumerable.todos (α := {ns}.Lectura)) {len(bits)} [\n  {casos}\n])\n")
    tmp = LEAN / "Gen" / f"{tag}-sens" / path.name
    tmp.parent.mkdir(parents=True, exist_ok=True)
    tmp.write_text(src)
    try:
        p = subprocess.run([str(LAKE), "env", "lean", str(tmp)], cwd=LEAN, capture_output=True, text=True,
                           timeout=1200)
    except subprocess.TimeoutExpired:
        return [{"article": path.stem, "error": "timeout"}]
    m = re.search(r"^\[([\d, ]*)\]\s*$", p.stdout, re.M)
    if p.returncode != 0 or not m:
        return [{"article": path.stem, "error": (p.stdout + p.stderr)[:400]}]
    counts = [int(x) for x in m.group(1).split(",") if x.strip()]
    return [{"article": path.stem, "bit": i, **b, "decide": c, "casos": N_CASES}
            for i, (b, c) in enumerate(zip(bits, counts))]


def run(tag: str, workers: int = 4) -> list[dict]:
    files = sorted((LEAN / "Gen" / tag).glob("*.lean"))
    with ThreadPoolExecutor(workers) as ex:
        rows = [r for rs in ex.map(lambda f: probe(f, tag), files) for r in rs]
    rows.sort(key=lambda r: -r.get("decide", -1))
    (FORMAL / f"{tag}-sensibilidad.jsonl").write_text(
        "".join(json.dumps(r, ensure_ascii=False) + "\n" for r in rows))
    return rows
