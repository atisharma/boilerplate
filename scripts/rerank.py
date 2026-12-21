#!/pi/venvs/omnivoice/bin/python
"""Rank search results with the local MiniLM cross-encoder.

Run with the omnivoice virtual environment. The OCaml adapter invokes this
script with that interpreter explicitly; system Python is not supported.
"""

import json
import math
import os
import sys

import torch
from transformers import AutoModelForSequenceClassification, AutoTokenizer


def main():
    request = json.load(sys.stdin)
    query = request["query"]
    results = request["results"]
    positions = [result["position"] for result in results]
    if len(set(positions)) != len(positions):
        raise ValueError("duplicate result position")

    torch.set_num_threads(int(os.environ.get("OCAML_AGENT_RERANK_THREADS", "2")))
    model_path = os.environ.get(
        "OCAML_AGENT_RERANKER_MODEL", ""
    ) or "./models/cross-encoder/ms-marco-MiniLM-L6-v2"
    # Weights are provisioned into this local directory explicitly; the
    # runtime never downloads.
    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModelForSequenceClassification.from_pretrained(
        model_path, local_files_only=True
    )
    model.eval()

    pairs = [
        (query, result["title"] + "\n" + result["content"])
        for result in results
    ]
    inputs = tokenizer(pairs, padding=True, truncation=True, return_tensors="pt")
    with torch.no_grad():
        scores = model(**inputs).logits.reshape(-1).tolist()

    output = []
    for position, score in zip(positions, scores):
        score = float(score)
        if not math.isfinite(score):
            raise ValueError("non-finite reranker score")
        output.append({"position": position, "score": score})
    json.dump({"scores": output}, sys.stdout)


if __name__ == "__main__":
    main()
