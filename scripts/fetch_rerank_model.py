#!/usr/bin/env python3
"""Provision the reranker weights into the configured weights location.

Run once per machine, before reranking is used. The runtime reranker
loads weights only from this local directory; it never downloads.

The destination is OCAML_AGENT_RERANKER_MODEL, defaulting to
./models/cross-encoder/ms-marco-MiniLM-L6-v2. A complete set of weights,
config, and tokenizer files makes the run a no-op.
"""

import os
import sys

REPO_ID = "cross-encoder/ms-marco-MiniLM-L6-v2"
DEFAULT_PATH = "./models/cross-encoder/ms-marco-MiniLM-L6-v2"


def snapshot_download(*args, **kwargs):
    from huggingface_hub import snapshot_download as download

    return download(*args, **kwargs)


def weights_present(destination):
    has_weights = os.path.exists(
        os.path.join(destination, "pytorch_model.bin")
    ) or os.path.exists(os.path.join(destination, "model.safetensors"))
    has_config = os.path.exists(os.path.join(destination, "config.json"))
    has_tokenizer = os.path.exists(
        os.path.join(destination, "tokenizer.json")
    ) or os.path.exists(os.path.join(destination, "tokenizer_config.json"))
    return has_weights and has_config and has_tokenizer


def destination_path():
    return os.environ.get("OCAML_AGENT_RERANKER_MODEL", "") or DEFAULT_PATH


def main(destination=None):
    if destination is None:
        destination = destination_path()
    if weights_present(destination):
        print(f"weights already present at {destination}")
        return
    snapshot_download(REPO_ID, local_dir=destination)
    print(f"weights provisioned at {destination}")


if __name__ == "__main__":
    destination = destination_path()
    try:
        main(destination)
    except Exception as error:  # noqa: BLE001 - report and exit nonzero
        print(
            f"failed to provision reranker weights at {destination}: {error}",
            file=sys.stderr,
        )
        sys.exit(1)
