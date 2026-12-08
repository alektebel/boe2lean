"""Search the formalized articles for anomalies: permission/prohibition conflicts, dilemmas,
rules always displaced by an exception, unreachable rules.

For each Lean file in lean/Gen/<tag>/, sample random `Caso`s (Bool fields at random, Nat fields
around the thresholds that appear in the file), append a `#eval` of `LexBOE.analizar` to a copy
of the file, and parse the findings. Findings are candidates for manual review, not verdicts.
"""

import json
import random
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from .formalize import FORMAL, LAKE, LEAN

N_CASES = 1000
MAX_LECTURAS = 8


def fields(code: str) -> list[tuple[str, str]]:
    m = re.search(r"structure Caso where(.*?)deriving", code, re.S)
    out = []
    for line in (m.group(1) if m else "").splitlines():
        line = re.sub(r"--.*", "", line).strip()
        mm = re.match(r"(\w+)\s*:\s*(Bool|Nat|Centimos)\b", line)
        if mm:
            out.append((mm.group(1), mm.group(2)))
    return out


def thresholds(code: str) -> list[int]:
    consts = {k: int(v) for k, v in re.findall(r"def (\w+)\s*:\s*Nat\s*:=\s*(\d+)\s*$", code, re.M)}
    vals = {0, 1}
    for a, b in re.findall(r"(\d+)\s*\*\s*(\w+)", code):
        if b in consts:
            vals.add(int(a) * consts[b])
    # block comments may span lines; line comments must not (re.S would make `--.*` eat the file)
    body = re.sub(r"/-.*?-/", "", code, flags=re.S)
    body = re.sub(r"--[^\n]*|\"(?:[^\"\\]|\\.)*\"", "", body)
    vals |= {int(x) for x in re.findall(r"(?<![\w.])(\d+)(?![\w.])", body) if int(x) < 10**9}
    vals |= set(consts.values())
    return sorted({max(0, v + d) for v in vals for d in (-1, 0, 1)})


def cases(fs: list[tuple[str, str]], nums: list[int], n: int, seed: int) -> list[str]:
    rng = random.Random(seed)
    out = []
    for _ in range(n):
        parts = [f"{f} := {'true' if rng.random() < 0.5 else 'false'}" if t == "Bool" else f"{f} := {rng.choice(nums)}"
                 for f, t in fs]
        out.append("{ " + ", ".join(parts) + " }")
    return out


def textos(code: str) -> dict[str, str]:
    out = {}
    for block in re.split(r"\{\s*id\s*:=", code)[1:]:
        i = re.match(r'\s*"([^"]+)"', block)
        t = re.search(r'texto\s*:=\s*"((?:[^"\\]|\\.)*)"', block)
        if i:
            out[i.group(1)] = t.group(1) if t else ""
    return out


def probe(path: Path, tag: str, seed: int = 0) -> list[dict]:
    code = path.read_text()
    ns = re.search(r"^namespace (\S+)", code, re.M).group(1)
    fs = fields(code)
    lits = cases(fs, thresholds(code), N_CASES, seed)
    casos = ",\n  ".join(f"({c} : {ns}.Caso)" for c in lits)
    src = (code + f"\n\nopen LexBOE in\n#eval (analizar {ns}.normas "
           f"(submuestra (Enumerable.todos (α := {ns}.Lectura)) {MAX_LECTURAS}) [\n  {casos}\n]).forM IO.println\n")
    tmp = LEAN / "Gen" / f"{tag}-probe" / path.name
    tmp.parent.mkdir(parents=True, exist_ok=True)
    tmp.write_text(src)
    art = path.stem
    try:
        p = subprocess.run([str(LAKE), "env", "lean", str(tmp)], cwd=LEAN, capture_output=True, text=True, timeout=900)
    except subprocess.TimeoutExpired:
        return [{"article": art, "kind": "ERROR", "detail": "timeout"}]
    if p.returncode != 0:
        return [{"article": art, "kind": "ERROR", "detail": (p.stdout + p.stderr)[:500]}]
    tx = textos(code)
    out = []
    for line in p.stdout.splitlines():
        if not re.match(r"(CONFLICTO|DILEMA|REPARADORA|ANULADA|INALCANZABLE) ", line):
            continue
        kind, *rest = line.split()
        ids = [r for r in rest if "=" not in r]
        out.append({"article": art, "kind": kind, "ids": ids, "detail": " ".join(r for r in rest if "=" in r),
                    "textos": [tx.get(i, "") for i in ids]})
        if kind == "CONFLICTO":  # keep the witness case so it can be checked by hand
            out[-1]["witness"] = lits[int(re.search(r"caso=(\d+)", line).group(1))]
    return out


def run(tag: str, workers: int = 4, articles: list[str] | None = None) -> list[dict]:
    files = sorted((LEAN / "Gen" / tag).glob("*.lean"))
    if articles:
        files = [f for f in files if f.stem in articles]
    with ThreadPoolExecutor(workers) as ex:
        res = [r for rs in ex.map(lambda f: probe(f, tag), files) for r in rs]
    out = FORMAL / f"{tag}-anomalias.jsonl"
    out.write_text("".join(json.dumps({k: v for k, v in r.items() if v is not None}, ensure_ascii=False) + "\n"
                           for r in res))
    return res
