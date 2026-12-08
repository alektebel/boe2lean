import pytest

from boe2lean import llm


def test_paid_qdiv_models_refused(monkeypatch):
    monkeypatch.delenv("BOE2LEAN_ALLOW_PAID", raising=False)
    assert llm.split("qdiv:unlimited:qwen/qwen3.6-35b") == ("qdiv", "unlimited:qwen/qwen3.6-35b")
    for m in ("qdiv:subscription:moonshotai/kimi-k3", "qdiv:public:glm-5.3"):
        with pytest.raises(llm.PaidModelError):
            llm.split(m)
    monkeypatch.setenv("BOE2LEAN_ALLOW_PAID", "1")
    assert llm.split("qdiv:subscription:moonshotai/kimi-k3")[0] == "qdiv"
    assert llm.split("ollama:qwen3.6-35b-a3b")[0] == "ollama"  # other providers untouched
