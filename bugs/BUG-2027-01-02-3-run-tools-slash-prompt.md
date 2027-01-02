# BUG-2027-01-02-3: run-tools misparses a single-argument prompt containing '/' as a provider/model
**Severity**: Medium -- a free-text prompt containing a path or URL is rejected with a misleading error; workaround exists
**Component**: `bin/main.ml` (`resolve_model_command`)
**Discovered**: 2027-01-02 -- while setting up Clawdia's unattended email job on jupiter; the work order prompt contains `/srv/boilerplate/...` paths
**Status**: OPEN

**Symptom**
`run-tools <id> -- '<prompt>'` fails with `run-tools requires id and prompt`
when the prompt is a single argument containing `/`:

    boilerplate --session-dir /tmp/test run-tools test-session -- 'foo/bar'
    # run-tools requires id and prompt

The same command with a prompt without `/` proceeds to the session-file check:

    boilerplate --session-dir /tmp/test run-tools test-session -- 'foo bar'
    # /tmp/test/test-session.jsonl: open ...: No such file or directory

The error is misleading: the id and prompt were both supplied. A workaround is
to pass a short prompt without `/` and put the full text in
`[agent] system_prompt_file`.

**Root cause**
In `resolve_model_command` (`bin/main.ml:1734`), the positional provider/model
heuristic `legacy_provider` (`bin/main.ml:1755-1760`) treats
`String.contains first '/'` as a reason to take the first word after the id as
a provider/model, without the `List.length rest >= 2` guard used by the other
branches. When the prompt is a single argument containing `/`, `rest` has one
element, so `positional_provider = Some first` and
`prompt_words = List.tl rest = []`; the `prompt_words = []` check at
`bin/main.ml:1781` then returns `run-tools requires id and prompt`.

The `--` separator does not prevent the misparse: the repro above uses `--`
and still fails. The other `legacy_provider` branches (`first = ""` and
`List.length rest >= 2 && not default_selected`) include the length guard;
the `String.contains first '/'` branch does not.

**Fix directions**
A single argument after the id (`List.length rest = 1`) should be treated as
the prompt, not a provider/model, since a provider/model without a prompt is
invalid anyway. The `--` separator should make the following argument
unambiguously the prompt. The heuristic should not classify a free-text prompt
containing `/` as a provider/model.

**Where**
`bin/main.ml:1734-1792` (`resolve_model_command`), especially
`bin/main.ml:1755-1760` (`legacy_provider`) and `bin/main.ml:1781`
(`prompt_words = []` error).

**Related**
None.
