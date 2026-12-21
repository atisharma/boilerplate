#!/pi/venvs/omnivoice/bin/python
"""Provision the reranker weights into the configured weights location.

Run once per machine, before reranking is used. The runtime reranker
loads weights only from this local directory; it never downloads.

The destination is OCAML_AGENT_RERANKER_MODEL, defaulting to
./models/cross-encoder/ms-marco-MiniLM-L6-v2. An existing weights file
makes the run a no-op.
"""

import os
import sys

from huggingface_hub import snapshot_download

REPO_ID = "cross-encoder/ms-marco-MiniLM-L6-v2"
DEFAULT_PATH = "./models/cross-encoder/ms-marco-MiniLM-L6-v2"


def main():
    destination = os.environ.get("OCAML_AGENT_RERANKER_MODEL", "") or DEFAULT_PATH
    if os.path.exists(
        os.path.join(destination, "pytorch_model.bin")
    ) or os.path.exists(os.path.join(destination, "model.safetensors")):
        print(f"weights already present at {destination}")
        return
    snapshot_download(REPO_ID, local_dir=destination)
    print(f"weights provisioned at {destination}")


if __name__ == "__main__":
    destination = os.environ.get("OCAML_AGENT_RERANKER_MODEL", "") or DEFAULT_PATH
    try:
        main()
    except Exception as error:  # noqa: BLE001 - report and exit nonzero
        print(
            f"failed to provision reranker weights at {destination}: {error}",
            file=sys.stderr,
        )
        sys.exit(1)
