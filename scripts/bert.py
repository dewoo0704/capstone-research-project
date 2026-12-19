import numpy as np
import pandas as pd
import torch
from sentence_transformers import SentenceTransformer

torch.set_num_threads(2)
model = SentenceTransformer(
    "sentence-transformers/all-MiniLM-L6-v2",
    revision="c9745ed1d9f207416be6d2e6f8de32d1f16199bf",
    device="cpu",
)
tok = model.tokenizer
max_len = model.max_seq_length
payload = max_len - tok.num_special_tokens_to_add(pair=False)
d = pd.read_csv("output/data/text.csv", keep_default_na=False).pivot(
    index=["Pair_ID", "Media"], columns="Text_Type", values="Content"
)
texts = list(dict.fromkeys(x for x in d.values.flatten() if x.strip()))
ids = {
    text: tok.encode(text, add_special_tokens=False, truncation=False) for text in texts
}
assert all(len(v) > 0 for v in ids.values())


def chunk_text(text, cap):
    source_ids = ids[text]
    parts = []
    weights = []
    pos = 0
    while pos < len(source_ids):
        end = min(pos + cap, len(source_ids))
        # Keep WordPiece fragments of the same word together at chunk boundaries.
        while (
            end < len(source_ids)
            and end > pos
            and tok.convert_ids_to_tokens(source_ids[end]).startswith("##")
        ):
            end -= 1
        if end <= pos:
            raise ValueError("A single word exceeds the chunk payload")
        while True:
            decoded = tok.decode(
                source_ids[pos:end],
                skip_special_tokens=True,
                clean_up_tokenization_spaces=False,
            )
            actual = tok.encode(decoded, add_special_tokens=True, truncation=False)
            if len(actual) <= max_len:
                break
            end -= 1
            while (
                end < len(source_ids)
                and end > pos
                and tok.convert_ids_to_tokens(source_ids[end]).startswith("##")
            ):
                end -= 1
            if end <= pos:
                raise ValueError("Cannot fit a decoded source token")
        assert end > pos
        parts.append(decoded)
        weights.append(end - pos)
        pos = end
    assert sum(weights) == len(source_ids)
    return parts, np.array(weights, dtype=float)


def encode_documents(cap, label):
    all_parts = []
    metadata = []
    for text in texts:
        p, w = chunk_text(text, cap)
        metadata.append((text, len(all_parts), len(p), w))
        all_parts.extend(p)
    print(
        f"{label}: {len(texts)} unique documents, {len(all_parts)} chunks", flush=True
    )
    emb = model.encode(
        all_parts,
        batch_size=32,
        convert_to_numpy=True,
        normalize_embeddings=True,
        show_progress_bar=False,
    )
    vectors = {}
    nchunks = {}
    for text, start, n, w in metadata:
        v = np.average(emb[start : start + n].astype(np.float64), axis=0, weights=w)
        norm = np.linalg.norm(v)
        assert norm > 0
        vectors[text] = v / norm
        nchunks[text] = n
    return vectors, nchunks


vec, _ = encode_documents(payload, "Full transcripts")
out = d.reset_index()[["Pair_ID", "Media"]]
for col, key in zip(
    ["IG_Overall", "IG_Overlap", "IG_Original"],
    [
        "Chunked_Semantic_Distance",
        "Chunked_Overlap_Semantic_Distance",
        "Original_Distance",
    ],
):
    out[key] = [
        1 - np.dot(vec[x], vec[y]) if y.strip() else np.nan
        for x, y in zip(d.YT_Overall, d[col])
    ]
out.to_csv("output/data/bert.csv", index=False)
ref = pd.read_csv("data/reference/bert.csv").sort_values("Pair_ID")
np.testing.assert_allclose(
    out.iloc[:, 2:].to_numpy(), ref.iloc[:, 2:].to_numpy(), atol=1e-5
)
