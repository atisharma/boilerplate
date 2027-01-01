---
artifact_id: issue-2026-12-30-9
type: issue
version: 1
status: open
---

# ISSUE-2026-12-30-9: Return a one-line stub on repeat reads of unchanged files

**Kind**: work
**Raised by**: 2026-12-30 nanocoder assessment (conversation with Ati)
**Decision needed**: no; implementation unscheduled
**Closing condition**: Reading the same canonical path and the same line or byte
range again while the file is unchanged returns a one-line stub instead of the
body, returns the body again after a change or after compaction or resume, and
tests cover symlink targets, changed ranges, and compaction reset.

## The item

Long sessions can repeat `read_file` on the same path and range, spending
context on a body the model already holds. Returning a one-line stub on an
unchanged repeat read saves those tokens. This is a contract addition rather
than a defect: `project/SPEC.md:403` specifies paging and trailers but says
nothing about repeat reads.

## Evidence

- `lib/tools.ml:1940-1980` dispatches `read_file` to `/bin/cat`,
  `execute_paged_read`, or `execute_byte_paged_read` with no read tracker.
- `lib/context.ml:181` (`compact_old_tool_results`), called from
  `lib/agent_loop.ml:1242` and `lib/agent_loop.ml:1266`, replaces older tool
  results with one-line summaries. A stub tracker must forget any earlier body
  that compaction or message-cap eviction removed from the visible
  conversation, or the model receives a stub with no body to refer to.
- `project/SPEC.md:429-430` exempts `fetch_content` with `responseId` and
  `.boilerplate-results/` reads from output offloading; those retrieval paths
  must keep returning their body.
- Prior art: Nano-Collective/nanocoder
  [docs/features/tool-output-conventions.md](https://github.com/Nano-Collective/nanocoder/blob/main/docs/features/tool-output-conventions.md),
  section "Repeat reads". It compares modification time and size on the same
  canonical path and range, resolves symlinks by target, returns a stub such as
  `[file: src/app.ts ... already in context, unchanged since last read (120
  lines, 3456 bytes). pass start_line/end_line to read the body again.]`, and
  resets the tracker on compaction, message-cap eviction, `/resume`, `/tune`,
  and configuration wizard changes. Subagents keep a separate record.

## Proposed design

- Track `(canonical_target_path, paging_mode, offset, limit, mtime, size)` per
  conversation and per subagent. Resolve symlinks to their target before
  comparing, so editing the target makes the next read return the body.
- Emit the stub only when the earlier body is still present in the visible
  conversation. Clear tracked entries whose body compaction or message-cap
  eviction removed, and clear the tracker on session resume or `/new`.
- Keep all paging parameters, bounds, and truncation trailers unchanged for
  real reads. Exempt `fetch_content` `responseId` retrieval and
  `.boilerplate-results/` reads.
- Document the stub and its reset conditions in `project/SPEC.md` in the same
  commit, and extend tool and compaction tests.

## Non-goals

- No content hashing in the first increment; mtime plus size is the initial
  change check.
- No change to `search_files` result caching.

## Related

None.
