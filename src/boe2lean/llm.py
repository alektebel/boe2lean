"""OpenAI-compatible multi-provider client (Hugging Face router, local Ollama, NAN), with a disk cache.

Every request is cached by a hash of (model, messages, params, sample index), so
re-running an eval never re-bills, and a run is reproducible from the cache alone.
Usage (tokens, latency) is appended to data/cache/usage.jsonl for cost projection.
"""

import base64
import hashlib
import json
import os
import re
import time
from pathlib import Path

import httpx
from openai import OpenAI

from . import tracing
from .paths import CACHE

# Model ids carry their provider: "hf:Qwen/Qwen3.6-35B-A3B", "ollama:qwen3-vl:8b", "nan:qwen3.8-flash".
# All providers speak the OpenAI chat-completions protocol.
PROVIDERS = {
    # Hugging Face Inference Providers. Token needs the "Make calls to Inference Providers" permission.
    "hf": ("https://router.huggingface.co/v1", lambda: os.environ.get("HF_TOKEN")),
    "ollama": (os.environ.get("OLLAMA_URL", "http://localhost:11434/v1"), lambda: "ollama"),
    "nan": (
        os.environ.get("NAN_BASE_URL", "https://api.nan.builders/v1"),
        lambda: os.environ.get("NAN_API_KEY")
        or ((Path.home() / ".config/opencode/nan.key").read_text().strip()
            if (Path.home() / ".config/opencode/nan.key").exists() else None),
    ),
    # QDivZero (qdiv0.com). "unlimited:" models cost no credits on the Unlimited plan;
    # "subscription:"/"public:" models may. Key in $QDIV_key (exported from ~/.bashrc).
    "qdiv": ("https://api.qdiv0.com/v1", lambda: os.environ.get("QDIV_key") or os.environ.get("QDIV_KEY")),
}

MODELS = {
    # Local default: Qwen3.6-35B-A3B (multimodal, so it also does OCR), Unsloth UD-IQ4_XS via Ollama.
    "extract": os.environ.get("BOE2LEAN_EXTRACT_MODEL", "ollama:qwen3.6-35b-a3b"),
    "extract_strong": os.environ.get("BOE2LEAN_EXTRACT_STRONG_MODEL", "hf:Qwen/Qwen3.6-27B"),
    "ocr": os.environ.get("BOE2LEAN_OCR_MODEL", "ollama:qwen3.6-35b-a3b"),
}

_clients: dict[str, OpenAI] = {}


class PaidModelError(RuntimeError):
    pass


def check_free(provider: str, name: str) -> None:
    """QDivZero: only 'unlimited:' models are free on the user's plan. Anything else may spend
    credits, so it is refused unless BOE2LEAN_ALLOW_PAID=1 is set explicitly for that run."""
    if provider == "qdiv" and not name.startswith("unlimited:") and os.environ.get("BOE2LEAN_ALLOW_PAID") != "1":
        raise PaidModelError(f"qdiv:{name} may spend credits; use an 'unlimited:' model "
                             f"or set BOE2LEAN_ALLOW_PAID=1 for this run")


def split(model: str) -> tuple[str, str]:
    provider, sep, name = model.partition(":")
    if not sep or provider not in PROVIDERS:
        raise ValueError(f"model must be '<provider>:<id>' with provider in {list(PROVIDERS)}: {model!r}")
    check_free(provider, name)
    return provider, name


def _stream_once(url: str, key: str, body: dict) -> tuple[str, dict]:
    """One streamed chat completion. Streaming + a read timeout turns a silent server stall into a retry."""
    content, reasoning, usage = [], [], {}
    t0 = time.time()
    with httpx.stream("POST", f"{url}/chat/completions", json=body, timeout=httpx.Timeout(60, read=120),
                      headers={"Authorization": f"Bearer {key}", "User-Agent": "boe2lean"}) as r:
        if r.status_code != 200:
            raise httpx.HTTPStatusError(f"{r.status_code}: {r.read()[:300]!r}", request=r.request, response=r)
        for line in r.iter_lines():
            if not line.startswith("data: ") or line.endswith("[DONE]"):
                continue
            d = json.loads(line[6:])
            usage = d.get("usage") or usage
            for ch in d.get("choices") or []:
                delta = ch.get("delta") or {}
                content.append(delta.get("content") or "")
                reasoning.append(delta.get("reasoning_content") or delta.get("reasoning") or "")
    secs = time.time() - t0
    out = {"prompt_tokens": usage.get("prompt_tokens"), "completion_tokens": usage.get("completion_tokens"),
           "gen_tok_per_s": round(usage["completion_tokens"] / secs, 1) if usage.get("completion_tokens") else None,
           "thinking": "".join(reasoning) or None}
    return _THINK.sub("", "".join(content)).strip(), out


def _openai_compat(provider: str, name: str, messages: list[dict], params: dict) -> tuple[str, dict]:
    """OpenAI-compatible providers. With a schema, ask for strict json_schema output (the v2r
    'every field required' fix only works if the provider enforces the schema); fall back to
    json_object if the provider rejects it. Reasoning text, when returned, is kept for the cache."""
    url, key = PROVIDERS[provider]
    k = key()
    if not k:
        raise RuntimeError(f"no credentials for provider {provider!r}")
    body = {"model": name, "messages": messages, "temperature": params["temperature"], "seed": params["sample"],
            "max_tokens": params["max_tokens"], "stream": True, "stream_options": {"include_usage": True}}
    if params.get("think") is not None:  # vLLM/SGLang-style switch for hybrid Qwen models
        body["chat_template_kwargs"] = {"enable_thinking": params["think"]}
    formats = []
    if params["schema"]:
        formats.append({"type": "json_schema", "json_schema": {"name": "out", "schema": params["schema"], "strict": True}})
    if params["schema"] or params["json_mode"]:
        formats.append({"type": "json_object"})
    last = None
    for fmt in formats or [None]:
        for attempt in range(4):
            try:
                return _stream_once(url, k, body | ({"response_format": fmt} if fmt else {}))
            except httpx.HTTPStatusError as e:
                last = e
                if e.response.status_code == 400:
                    break  # format not supported: try the next one
                if e.response.status_code not in (429, 500, 502, 503, 504):
                    raise
            except (httpx.TimeoutException, httpx.TransportError) as e:
                last = e
            time.sleep(min(60, 5 * 2**attempt))
    raise RuntimeError(f"{provider}:{name} failed after retries: {last}")


def client(provider: str) -> OpenAI:
    if provider not in _clients:
        url, key = PROVIDERS[provider]
        k = key()
        if not k:
            raise RuntimeError(f"no credentials for provider {provider!r}")
        _clients[provider] = OpenAI(base_url=url, api_key=k, default_headers={"User-Agent": "boe2lean"})
    return _clients[provider]


def list_models(provider: str = "hf") -> list[str]:
    return sorted(f"{provider}:{m.id}" for m in client(provider).models.list().data)


_THINK = re.compile(r"<think>.*?</think>", re.S)


def chat(
    model: str,
    messages: list[dict],
    *,
    temperature: float = 0.0,
    json_mode: bool = False,
    schema: dict | None = None,
    think: bool | None = None,
    sample: int = 0,
    max_tokens: int = 8192,
    gen_name: str = "llm.chat",
) -> str:
    """One chat completion, cached on disk.

    schema: JSON schema for constrained decoding (Ollama); other providers fall back to json_mode.
    think:  reasoning on/off for hybrid models (Qwen3.x). None = model default.
    sample: sample index; also the seed, so k samples are reproducible.
    """
    params = {
        "temperature": temperature, "json_mode": json_mode, "schema": schema, "think": think,
        "max_tokens": max_tokens, "sample": sample,
    }
    key = hashlib.sha256(json.dumps([model, messages, params], sort_keys=True).encode()).hexdigest()
    path = CACHE / "llm" / key[:2] / f"{key}.json"
    provider, name = split(model)
    gen_params = {k: v for k, v in params.items() if k != "schema"} | {"schema": bool(schema)}

    with tracing.observation(
        gen_name, as_type="generation", model=name, input=tracing.media_safe(messages),
        model_parameters=gen_params, metadata={"provider": provider, "cache_key": key},
    ) as gen:
        if path.exists():
            content = json.loads(path.read_text())["content"]
            gen.update(output=content, metadata={"cached": True})
            return content

        t0 = time.time()
        try:
            if provider == "ollama":
                content, usage = _ollama(name, messages, params)
            else:
                content, usage = _openai_compat(provider, name, messages, params)
        except Exception as e:
            gen.update(level="ERROR", status_message=str(e)[:500])
            raise
        seconds = round(time.time() - t0, 2)
        thinking = usage.pop("thinking", None)
        gen.update(
            output=content,
            usage_details={"input": usage.get("prompt_tokens") or 0, "output": usage.get("completion_tokens") or 0},
            metadata={"cached": False, "seconds": seconds, "gen_tok_per_s": usage.get("gen_tok_per_s"),
                      "thinking": thinking},
        )

    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps({"model": model, "params": params, "content": content, "thinking": thinking},
                                ensure_ascii=False))
    with (CACHE / "usage.jsonl").open("a") as f:
        f.write(json.dumps({"model": model, "think": think, **usage, "seconds": seconds}) + "\n")
    return content


OLLAMA_NATIVE = os.environ.get("OLLAMA_HOST_URL", "http://localhost:11434")


def _ollama(name: str, messages: list[dict], params: dict) -> tuple[str, dict]:
    """Native /api/chat: supports JSON-schema constrained decoding, think on/off and images."""
    msgs = []
    for m in messages:
        if isinstance(m["content"], list):  # OpenAI-style multimodal parts -> Ollama {content, images}
            text = " ".join(p["text"] for p in m["content"] if p["type"] == "text")
            imgs = [p["image_url"]["url"].split(",", 1)[1] for p in m["content"] if p["type"] == "image_url"]
            msgs.append({"role": m["role"], "content": text, "images": imgs})
        else:
            msgs.append(m)
    body = {
        "model": name,
        "messages": msgs,
        "stream": False,
        "options": {"temperature": params["temperature"], "seed": params["sample"],
                    "num_predict": params["max_tokens"], "num_ctx": int(os.environ.get("OLLAMA_NUM_CTX", 16384)),
                    # layers on GPU. Ollama's auto choice left ~1 GB on an 8 GB card (4 tok/s);
                    # 16 layers gave 27 tok/s on the RTX 5060 Laptop. Lower it if you hit OOM.
                    "num_gpu": int(os.environ.get("OLLAMA_NUM_GPU", 16))},
    }
    if params["schema"]:
        body["format"] = params["schema"]
    elif params["json_mode"]:
        body["format"] = "json"
    if params["think"] is not None:
        body["think"] = params["think"]
    r = httpx.post(f"{OLLAMA_NATIVE}/api/chat", json=body, timeout=1800)
    r.raise_for_status()
    d = r.json()
    content = _THINK.sub("", d["message"].get("content", "")).strip()
    return content, {"thinking": d["message"].get("thinking"), "prompt_tokens": d.get("prompt_eval_count"), "completion_tokens": d.get("eval_count"),
                     "gen_tok_per_s": round(d["eval_count"] / (d["eval_duration"] / 1e9), 1)
                     if d.get("eval_duration") else None}


def image_message(prompt: str, png: bytes) -> list[dict]:
    b64 = base64.b64encode(png).decode()
    return [
        {
            "role": "user",
            "content": [
                {"type": "text", "text": prompt},
                {"type": "image_url", "image_url": {"url": f"data:image/png;base64,{b64}"}},
            ],
        }
    ]


def parse_json(text: str) -> dict:
    """Tolerate ```json fences and leading prose around a single JSON object."""
    text = re.sub(r"^```(?:json)?\s*|\s*```$", "", text.strip())
    start, end = text.find("{"), text.rfind("}")
    return json.loads(text[start : end + 1])
