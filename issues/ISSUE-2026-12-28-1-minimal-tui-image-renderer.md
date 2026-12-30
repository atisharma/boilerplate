---
artifact_id: issue-2026-12-28-1
type: issue
version: 1
status: deferred
---

# ISSUE-2026-12-28-1: Add minimal live TUI image rendering

**Kind**: work
**Raised by**: 2026-12-28 design scoping (Nereus)
**Decision needed**: no; deferred 2026-12-29 pending a mature upstream kitty
library with supported Notty integration.
**Closing condition**: An agent can invoke `show_image` for a valid PNG and the
current TUI displays it inline with kitty graphics when supported. Unsupported
terminals retain the text tool result and image path, and the default
`get_messages` projections and durable non-user message validation remain
unchanged.

## Context

The model-facing `view_image` path already sends images to the model. It appends
a durable user image message and converts that message to an `image_url` data URI
in the next model request.

The terminal UI currently receives placeholders. `Content.display_content` and
`Image.safe_content` sanitise image payloads for RPC and terminal display, so the
TUI cannot render the existing model-request `image_url` representation.

This issue covers a separate boilerplate-to-TUI display path for a live agent
tool. It does not change the model-input path.

## Proposed minimal design

1. Add a `show_image(path)` tool schema and agent-loop interception.
   Reuse `Image.load_path` root confinement, regular-file checks, and existing
   size bounds. Only PNG display is in the first increment.
2. Return a text-only tool result to the model. Do not append a durable user
   image message and do not require model image-input support for this
   display-only tool.
3. Add an optional, transient image field to the existing RPC `tool_result`
   event, correlated by `toolCallId`. Prefer `{path, mimeType, size}` with a
   canonical absolute path and no bytes; the TUI loads the image once through
   the existing bounded validation path. If bytes are required, use a dedicated
   display-specific raw bound of 256-512 KiB, not `Image.max_raw_bytes`, and
   reject or omit oversized images with the text-plus-path fallback. Do not put
   base64 in persisted tool-result `details`.
4. Extend the TUI entry model to associate the image with the tool result and
   render it locally with `kittyimg`. Coordinate raw kitty escape output with
   Notty, including cursor and redraw behaviour.
5. If kitty graphics are unavailable, the TUI displays the text tool result and
   image path instead. Do not silently fall back to another terminal protocol.

## Design review (2026-12-29)

A `deepseek-flash`-backed review recommended keeping the optional field on
`tool_result` for atomic delivery and correlation by `toolCallId`, but not
carrying multi-megabyte base64 inline under the current RPC framing.
`Image.max_raw_bytes` is 4 MiB, producing about 5.6 MiB of base64, while
`max_rpc_output_bytes` is 1 MiB and `read_line_nonblocking` has no line-size
cap.

The review also recommends:

- Pass the display image through a separate transient return value or callback,
  not through `Tool.output` or `details` and then strip it. `agent_loop.ml`
  persists the tool result before invoking `on_tool_result`.
- Store the image only on live TUI entries, keyed by `toolCallId`, and clear it
  on session switch. A missing, malformed, oversized, or unreadable image must
  leave the model-facing text result unchanged and use the text-plus-path
  fallback. An unmatched `toolCallId` must still create a fallback entry.
- Inspect `lib/rpc.ml`, `lib/agent_loop.ml`, `lib/tools.ml`, `lib/image.ml`,
  `lib/tui_state.ml`, `lib/tui.ml`, `lib/tui_images.ml`, and
  `bin/main.ml terminal_print_tool_result`.
- Extend RPC, agent-loop, TUI, tools, and vision tests for event shape,
  oversized rejection, durable-message isolation, replay exclusion, fallback,
  and redraw behaviour. Keep durable non-user image validation unchanged.

## Deferred design (2026-12-29)

Implementation is deferred pending a mature upstream kitty graphics library
with supported Notty integration. The earlier path-only transport and
live-only scope are retained for reconsideration, but `kittyimg` 0.1 is not
currently sufficient: its README calls it WIP, its released API writes
directly to stdout, and the Notty integration remains an open upstream PR.
No image-rendering implementation is scheduled.

## Non-goals

- Historical replay or durable image-bearing tool-result messages.
- Rendering existing durable user images during session replay.
- JPEG, GIF, WebP, sixel, or other terminal protocols in the first increment.
- Changes to `get_messages`, model request conversion, compaction, Markdown, or
  the existing `view_image` behaviour.
- Popup windows, X11 forwarding, or Waypipe integration.

## Alternatives considered

Popup viewers and Waypipe require display forwarding or an equivalent display
socket. They do not solve headless SSH terminal display and are excluded from
this issue.

## Verification

- Unit tests for schema validation, path confinement, PNG payload bounds, event
  shape, and TUI fallback.
- RPC regression tests proving default `get_messages` and durable non-user image
  validation are unchanged.
- A regression test proving `show_image` leaves the durable message list and
  subsequent model-request conversion unchanged.
- Manual tests: Ati will use foot (no kitty), ghostty (kitty), and screen. The
  current development shell has `TERM=dumb` and cannot provide either kitty or
  unsupported-terminal coverage.
- Run the focused image, vision, and TUI tests and the full test suite before
  merge.

## Rough size

Approximately 400-650 added or changed LOC including tests and documentation,
with the high end assuming inline rendering. This is an estimate, not an
implementation measurement.
