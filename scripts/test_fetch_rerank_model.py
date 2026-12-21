#!/usr/bin/env python3
"""Mocked checks for fetch_rerank_model.py.

Run with:
  python3 -m unittest discover -s scripts -p 'test_*.py'
"""

import importlib.util
import os
import sys
import tempfile
import unittest
from unittest import mock

spec = importlib.util.spec_from_file_location(
    "fetch_rerank_model", os.path.join(os.path.dirname(__file__), "fetch_rerank_model.py")
)
fetch = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fetch)


class FetchRerankModelTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)

    def run_main(self, env_value):
        with mock.patch.dict(os.environ, {"OCAML_AGENT_RERANKER_MODEL": env_value}):
            with mock.patch.object(fetch, "snapshot_download") as download:
                fetch.main()
        return download

    def test_env_destination_is_used(self):
        target = os.path.join(self.tmp.name, "weights")
        download = self.run_main(target)
        download.assert_called_once_with(fetch.REPO_ID, local_dir=target)

    def test_empty_env_uses_default(self):
        download = self.run_main("")
        download.assert_called_once_with(fetch.REPO_ID, local_dir=fetch.DEFAULT_PATH)

    def test_existing_weights_are_a_no_op(self):
        target = os.path.join(self.tmp.name, "weights")
        os.makedirs(target)
        for name in ("model.safetensors", "config.json", "tokenizer_config.json"):
            open(os.path.join(target, name), "w").close()
        download = self.run_main(target)
        download.assert_not_called()

    def test_partial_weights_trigger_download(self):
        target = os.path.join(self.tmp.name, "weights")
        os.makedirs(target)
        open(os.path.join(target, "model.safetensors"), "w").close()
        download = self.run_main(target)
        download.assert_called_once_with(fetch.REPO_ID, local_dir=target)

    def test_download_failure_propagates(self):
        target = os.path.join(self.tmp.name, "weights")
        with mock.patch.dict(os.environ, {"OCAML_AGENT_RERANKER_MODEL": target}):
            with mock.patch.object(
                fetch, "snapshot_download", side_effect=RuntimeError("offline")
            ):
                with self.assertRaises(RuntimeError):
                    fetch.main()


if __name__ == "__main__":
    unittest.main()
