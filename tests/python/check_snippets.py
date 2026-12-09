"""Semantic check of generated Python snippets (run by tests/testthat/test-snippets.R).

Each snippet is executed with stubbed libraries:
  * huggingface_hub.InferenceClient: every method call is bound against the REAL
    InferenceClient signature (inspect.signature(...).bind), so wrong method names
    or arguments fail; nothing is sent over the network.
  * transformers.pipeline: the task must be a real transformers pipeline task.
  * requests.post, getpass: stubbed.
  * Other heavy imports (torch, sentence_transformers, diffusers, llama_cpp,
    soundfile, numpy): replaced by permissive mocks; for these only syntax and
    flow are checked.
Usage: python check_snippets.py file1.py file2.py ...  -> prints "OK <file>" or "FAIL <file>: <error>"
"""
import importlib, inspect, os, sys, types
from unittest import mock

real_hub = importlib.import_module("huggingface_hub")
from huggingface_hub import InferenceClient as RealClient
from transformers.pipelines import SUPPORTED_TASKS, TASK_ALIASES

VALID_TASKS = set(SUPPORTED_TASKS) | set(TASK_ALIASES)


class StubChatCompletions:
    def create(self, **kw):
        inspect.signature(RealClient.chat_completion).bind(None, **kw)
        return mock.MagicMock()


class StubClient:
    def __init__(self, *a, **kw):
        inspect.signature(RealClient.__init__).bind(None, *a, **kw)
        self.chat = types.SimpleNamespace(completions=StubChatCompletions())

    def __getattr__(self, name):
        real = getattr(RealClient, name)  # AttributeError if the method does not exist

        def call(*a, **kw):
            inspect.signature(real).bind(None, *a, **kw)
            return mock.MagicMock()
        return call


def fake_pipeline(task, *a, **kw):
    if task not in VALID_TASKS:
        raise ValueError(f"not a transformers pipeline task: {task}")
    p = mock.MagicMock()
    p.tokenizer.mask_token = "[MASK]"
    return p


def run(path):
    hub = types.ModuleType("huggingface_hub")
    hub.InferenceClient = StubClient
    hub.snapshot_download = lambda *a, **k: "/tmp/model"
    tf = types.ModuleType("transformers")
    tf.pipeline = fake_pipeline
    tf.__getattr__ = lambda name: mock.MagicMock()
    req = types.ModuleType("requests")
    req.post = lambda *a, **k: mock.MagicMock(json=lambda: {"data": [{"embedding": [0.1, 0.2]}] * 3})
    gp = types.ModuleType("getpass")
    gp.getpass = lambda *a, **k: "hf_test"
    mods = {"huggingface_hub": hub, "transformers": tf, "requests": req, "getpass": gp}
    for heavy in ["torch", "sentence_transformers", "diffusers", "llama_cpp", "soundfile", "numpy"]:
        mods[heavy] = mock.MagicMock()
    src = open(path).read()
    with mock.patch.dict(sys.modules, mods), mock.patch("builtins.open", mock.mock_open()), \
         mock.patch("builtins.print"):
        exec(compile(src, path, "exec"), {"__name__": "__main__"})


for f in sys.argv[1:]:
    try:
        run(f)
        print("OK", f)
    except Exception as e:  # report and continue
        print("FAIL", f, type(e).__name__, str(e)[:200])
