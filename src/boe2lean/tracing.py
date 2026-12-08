"""Langfuse tracing. Active only when LANGFUSE_PUBLIC_KEY and LANGFUSE_SECRET_KEY are set
(plus LANGFUSE_BASE_URL for self-hosted / EU cloud); otherwise every helper is a no-op, so the
pipeline never depends on Langfuse being up. Disable explicitly with BOE2LEAN_TRACING=0.

Layout in Langfuse
- session  = one pipeline run ("extract-<model>-<stamp>", "ocr-<stamp>")
- trace    = one unit of work (apartado × sample, or page × engine)
- children = llm generations (incl. repairs and cache hits), validation spans
- scores   = eval results on the trace (hallucinated spans, value errors, cue recall, gold F1,
             CER…), so traces can be filtered by failure type. Score ids are deterministic,
             so re-running `boe2lean eval` updates scores instead of duplicating them.
"""

import os
from contextlib import contextmanager, nullcontext

_client = None


def enabled() -> bool:
    return (
        os.environ.get("BOE2LEAN_TRACING", "1") != "0"
        and bool(os.environ.get("LANGFUSE_PUBLIC_KEY"))
        and bool(os.environ.get("LANGFUSE_SECRET_KEY"))
    )


def client():
    global _client
    if _client is None and enabled():
        from langfuse import get_client

        _client = get_client()
    return _client


class _Noop:
    id = None
    trace_id = None

    def update(self, **_):
        return self

    def score(self, **_):
        pass

    def score_trace(self, **_):
        pass


@contextmanager
def observation(name: str, as_type: str = "span", **kw):
    """Child observation of the current context (or a new trace if none)."""
    c = client()
    if c is None:
        yield _Noop()
        return
    with c.start_as_current_observation(name=name, as_type=as_type, **kw) as obs:
        yield obs


def session(session_id: str, tags: list[str], metadata: dict | None = None):
    """Trace-level attributes propagated to everything created inside."""
    if client() is None:
        return nullcontext()
    from langfuse import propagate_attributes

    return propagate_attributes(
        session_id=session_id, tags=tags, metadata={k: str(v) for k, v in (metadata or {}).items()}
    )


def current_trace_id() -> str | None:
    c = client()
    return c.get_current_trace_id() if c else None


def score(trace_id: str | None, name: str, value, comment: str | None = None, data_type: str | None = None):
    c = client()
    if c is None or trace_id is None or value is None:
        return
    c.create_score(
        trace_id=trace_id,
        name=name,
        value=value,
        comment=comment,
        data_type=data_type,
        score_id=f"{trace_id}-{name}",  # idempotent: re-evals overwrite
    )


def media_safe(messages: list[dict]) -> list[dict]:
    """Replace inline base64 images with LangfuseMedia so they upload as attachments."""
    if client() is None:
        return messages
    from langfuse import LangfuseMedia

    out = []
    for m in messages:
        if isinstance(m.get("content"), list):
            parts = []
            for p in m["content"]:
                if p.get("type") == "image_url" and p["image_url"]["url"].startswith("data:"):
                    parts.append({"type": "image", "image": LangfuseMedia(base64_data_uri=p["image_url"]["url"])})
                else:
                    parts.append(p)
            out.append({**m, "content": parts})
        else:
            out.append(m)
    return out


def flush():
    c = client()
    if c is not None:
        c.flush()
