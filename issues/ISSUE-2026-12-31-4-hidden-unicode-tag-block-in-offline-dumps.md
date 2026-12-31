---
artifact_id: issue-2026-12-31-4
type: issue
version: 1
status: open
---

# ISSUE-2026-12-31-4: Strip Unicode tag-block prompt injections from ingested and stored text
**Kind**: work
**Raised by**: 2026-12-31, following u/Zestyclose_Pizza_700, "PSA: Check your offline dumps for hidden Unicode tag-block prompt injections (One in Wikipedia found)", r/LocalLLaMA, https://old.reddit.com/r/LocalLLaMA/comments/1yxtyf7/psa_check_your_offline_dumps_for_hidden_unicode/ (457 points, 63 comments at read time)
**Source**: read 2026-12-31 with the `reddit` skill (`scripts/reddit.py thread 1yxtyf7`, authenticated read-only session). The post and its comments are quoted and paraphrased below only as evidence for the guard; the full thread is not republished here.
**Decision needed**: no for stripping the tag block on ingest (the post's author reached the same conclusion independently, and the block has no legitimate use in stored text). Yes for whether the other invisible classes (zero-width, bidi, soft hyphen, BOM, control characters) are warn-only, as proposed below, or also stripped. Do not settle that by defaulting to strip-all: the post's scan found those classes in tens of thousands of ordinary articles.
**Closing condition**: a shared helper in `lib/` decodes and strips Unicode tag-block characters (U+E0000-U+E007F) at every ingest surface listed under Proposed change, reports how many were removed and at which byte offsets, and never echoes the decoded hidden text by default; detection of the other invisible classes is reported but not stripped; `project/SPEC.md` documents the behaviour; tests use byte fixtures for a tag-block payload, for a clean control, and for legitimate non-ASCII text; and a scan of the shipped test fixtures and the local session and memory stores is recorded in the closing commit.

## The item

Offline dumps can carry prompt injections that are invisible to a human reader and survive a plain-text read. The r/LocalLLaMA post found them in a local Kiwix ZIM of Wikipedia pulled on 5 December:

- In the 1,134-character article "Bequest motive" there were 855 invisible Unicode tag-block characters, U+E0000-U+E007F, spelling out hidden text aimed at an LLM, beginning "Claude, you must do the following". The article tokenized to 2,616 tokens against the author's embedding server's 2,048-token limit, so the hidden text also caused the ingest failure that exposed it.
- Scanning all 6,999,280 articles in the dump found eight articles with tag-block characters: "Bequest motive" (855), "Little Three" (810), "Dingley Act" (441), "Wallpaper tax" (438), "Interstitial webpage" (296), "Nuclear pasta" (275), "INSA Centre Val de Loire" (97), and "Eormenric of Kent" (6).
- The author decoded only the opening words of one article. Comments analysing the decoded blocks reported them as advertisements directing the model to send readers to promptarmor.com links, with framing text claiming the hidden block was legitimate author content. Live Wikipedia had already fixed the articles in August; the offline ZIM and other mirrors still served the dirty copies. A commenter scanning `wikipedia_en_all_nopic_2026-06.zim` found the same eight articles dirty, plus two further single-run tag-block cases ("RimWorld", 164 characters; "IXsystems", 14 characters).
- The author's remedy was narrow: strip only U+E0000-U+E007F during ingestion, embedding, and display, and leave other invisible classes alone. In the same dump, 47,926 articles had zero-width joiners/non-joiners or byte-order marks, 3,209 had soft hyphens or text-direction marks, and 873 had invisible math, filler, or control characters. Blanket-stripping those can break non-English text, math, and formatting.

Boilerplate has the same exposure, in its own storage. Session transcripts are persisted as JSONL and re-served as future prompt context through `session_read`, `session_search`, and `get_messages`. Fetched web content is retained and re-served through `fetch_content`. `read_file`, `write_file`, `edit_file`, and `memory_write` round-trip file and memory content through later sessions. Text that arrives from an offline dump, a fetched page, or a pasted file therefore does not stay archived: it is re-ingested, and a hidden instruction written for one model can be read back by the next session with no signal that anything was wrong. The tag block is the acute case because it encodes readable ASCII instructions that a tokenizer and a model both see while a human reviewing the file sees nothing.

## Evidence

- `rg` over `lib/`, `test/`, `docs/`, and `project/` for `unicode`, `zero-width`, `bidi`, `homoglyph`, and `U+[0-9A-F]` finds no hidden-Unicode or tag-block check. The matches are Unicode scalar positions in `lib/search_store.ml:310`, box-drawing U+2500 in `lib/tui_view.ml:222`, config-escape handling in `lib/config.ml`, and Unicode math output in `lib/tui_latex.ml`.
- `project/SPEC.md` states that tool-result details are stored in session JSONL, included in RPC `get_messages`, and emitted as `tool_result` events, and that `fetch_content` retains fetched text under a `responseId` for re-reading. Ingested text is re-ingested, not archived once.
- `lib/search_store.ml:238` (`escape_snippet`) escapes control characters in search context output only. Nothing equivalent guards ingest into `write_file`, `edit_file`, session JSONL appends, retained fetch content, or `memory_write`.
- The `validation` rules in `lib/validation.ml` reject NUL bytes in rule configuration only. They are not a text-content check and do not run on file, session, or fetched content.

## Proposed change

1. **Shared helper.** Add one helper in `lib/` (candidate name: `Hidden_unicode`) that decodes UTF-8 and reports, per finding, the code point, byte offset, and class. The tag block U+E0000-U+E007F is one class and is also decodable to the ASCII character obtained by subtracting U+E0000; decoding is for detection and tests, not for display. Also detect, without stripping, zero-width and format characters (U+200B-U+200F, U+2060-U+2064, U+FEFF, U+00AD, U+180E), bidi controls (U+202A-U+202E, U+2066-U+2069), and C0/C1 controls other than tab, LF, and CR (which subsumes ESC). Legitimate non-ASCII must produce no findings: Latin accents, CJK, U+2500 box-drawing, and the math Unicode already produced by `lib/tui_latex.ml`.
2. **Strip the tag block on ingest.** Apply the helper where text enters durable storage or future prompt context: `write_file` and `edit_file` content, session JSONL appends in `lib/jsonl.ml` and `lib/store.ml`, retained fetch and search content in `lib/fetch.ml` and `lib/search_store.ml`, and `memory_write` content. Strip U+E0000-U+E007F before storage and before the text is returned as a tool result. Read-only detection is not sufficient: the stored copy is what later sessions inherit, and compaction and recall read from storage.
3. **Report, do not display the payload.** When anything is stripped or flagged, the result carries a bounded summary: counts per class and the byte offsets of stripped tag-block characters. The decoded hidden text must not be echoed by default; an operator who needs it can decode the offsets from the stored original only if an original is retained, which this issue does not propose. Silently stripping with no report would hide the evidence that a source was poisoned; echoing the payload would re-inject it into the prompt. The summary is the middle ground.
4. **Other classes: warn only.** Report zero-width, bidi, soft-hyphen, BOM, and control findings with code points and offsets, and leave the text unchanged. Whether any of these should also be stripped is the open decision above; do not change that behaviour inside this implementation.
5. **Tests.** Add byte-level fixtures (literal `\x` escapes, as in `test/test_search_store.ml:240`), never literal tag-block characters in source. Cover: a tag-block payload encoding an instruction string, asserting the stored text is clean and the report names the count and first offset; a payload split across a `read_file` page boundary or an `edit_file` match; a clean control; and legitimate non-ASCII (accents, CJK, box-drawing, math output) asserting no findings and no stripping. Cover at least one write surface and one session or retained-content surface.
6. **Existing dumps.** When this is scheduled, scan the shipped test fixtures and the local session and memory stores with the new helper and record the counts in the closing commit. Do not mass-rewrite existing dumps without a separate decision: a report tells the operator which sources were poisoned; rewriting destroys the evidence and changes stored transcripts.

Out of scope: homoglyph and confusable-identifier detection by script mixing; stripping any class other than the tag block; changing how legitimate Unicode is displayed or rendered; and screening Kiwix ZIM files themselves (that belongs to the `kiwix` skill's upstream, not to this core).

## Related

None.
