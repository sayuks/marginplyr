# Existing-tool retrieval demonstration

Investigated: 2026-11-04
Revised: 2026-12-10 — tool output measured in Claude Code 2.1.340 and read from Codex source; `design/agents/retrieval.md`

## Scope

The user superseded #1200's custom-command implementation with instructions
using existing tools. This demonstration exercised the replacement procedure
in `design/agents/retrieval.md`, prepared after local commit
`2cd2bf7ddedc52fa090fede79418b47c982e693c`. It used R 4.6.1, jsonlite 2.0.0
and this session's ordinary shell tool with `max_output_tokens = 350` per
response. It added no repository launcher, parser, test harness or CI job.

Temporary fixtures, one-off query and response receipts were held outside the
worktree at `/private/tmp/marginplyr-1200-existing-10cea39fbd906`. Their presence
was temporary evidence, not a prerequisite for later use of the procedure.

## Required document beyond one response budget

Base R generated 80 lines with
`sprintf("A%03d Required paragraph %03d: retain this ordinary source text.", 1:80, 1:80)`.
The UTF-8 file held 5,040 bytes and MD5
`4e3c269bd952dfd8a085f843cda4828d`.

Eight separate shell responses used `readLines()`, ordinary vector selection
and `cat()` to display ranges 1-10, 11-20, 21-30, 31-40, 41-50, 51-60, 61-70
and 71-80. Each response displayed the source name, digest, range, total extent
and the next unread range. The digest stayed the same. Returned record IDs
were exactly A001 through A080, in order, with no repeated or missing range.
The shell reported 181 tokens for each of the first seven responses and 180
for the last; none was truncated. The final unread range was empty.

## Independent documents beyond a combined response budget

Base R generated two 20-line documents using
`sprintf("%s-%02d Independent required document content for this range.", name, 1:20)`
with names `first` and `second`. They held 1,260 and 1,280 bytes respectively.
Their digests were `32caf3a90941c48d88be88909a1afa9e` and
`6059cc9d12db6a1be5298db948e9802c`.

Each document was read once in its own response. The shell reported 342 and
347 tokens, a combined 689 exceeding the 350-token per-response budget. Both
responses were intact. After the first, working progress recorded first as
complete and second as unread 1-20; after the second, both were complete.
No document or range was reread. This avoided an aggregate cutoff by keeping
the responses separate; it did not demonstrate recovery after a real cutoff.

## A single oversized JSONL record

A seven-record fixture included a selected event carrying the value
`strrep("large payload ", 10000)`, three events excluded by tool/type/time,
malformed JSON at line 5, a missing requested value at line 6 and an explicit
null value at line 7. The large scalar alone held 140,000 bytes.

A one-off R query read one line at a time, parsed with
`jsonlite::fromJSON(..., simplifyVector = FALSE)`, selected type
`response_item`, tool `exec_command` and the UTC day 2026-11-04. It projected
line number, type, timestamp, tool, value byte count and presence/null state.
It printed none of the large value's text. Its 138-token response reported:

```text
scanned: 7; matched: 3; malformed_lines: [5]; missing_value_lines: [6]
scan_finished: true; selection_complete: false
line 1: value_bytes 140000, state present
line 6: value_bytes null, state missing
line 7: value_bytes null, state null
```

## Limits

These observations established that the existing tools supported the three
concrete retrieval tasks in this session. They did not establish automatic
coverage enforcement, reliable behavior across all agents or hosts, recovery
from a host that silently discarded output, or an end-to-end accuracy gain.
The operator selected ranges, inspected delivery and tracked unread content.
The one-off log query targeted the fixture's known schema; it was not a new
general-purpose log reader. Neither a source byte size nor a line-count cap
was treated as an exact host token count.

## Revisions (2026-12-10)

This section re-examined the procedure against the two runtimes then in use.
The findings above stand as what was shown on 2026-11-04.

**What #1200 was written against.** The session #1200 cited
(`01a1a1c4-36fd-7e31-a12c-66f5fbc4e0af`, 2026-11-03) ran in Codex code mode.
Re-reading it showed the truncation was announced, not silent: each batched
`functions.exec` cell began `Warning: truncated output (original token count:
N)` and cut its body in the middle with `…N tokens truncated…`. Nothing kept
the cut text, and because several documents shared one cell, the reader could
not tell which had been cut. The `max_output_tokens = 350` above was the
demonstration's own argument, not a runtime default.

**Claude Code 2.1.340, measured 2026-12-10** (with
<https://code.claude.com/docs/en/tools-reference>, *Output limits* and
*Large files*):

| Case | Observed |
|---|---|
| Read, 3.5 MB file | Refused, naming the 256KB limit and offset/limit |
| Read, 200 KB file of about 143k tokens | Lines 1–423, then "PARTIAL view … Call Read with offset=424" |
| Read, one 280 KB line with offset=1 limit=1 | Refused on the 25,000-token limit; offset/limit cannot split a line |
| Read, 2,100- and 2,500-line files; an 11,520-character line | Delivered whole, no notice |
| Bash, exit 0, 70,000 characters | Saved in full to a `tool-results/` file it named, with a 2 KB preview |
| Bash, nonzero exit, 70,000 characters | Head, `... [20012 characters truncated] ...`, and a tail ending near character 30,000; the remaining ~40,000 characters were dropped with no notice and no file |

The last row was reproduced the same day with 10,000 numbered lines and exit
status 1: the display ended at line 1,667.

**Codex, source read at `rust-v0.175.0` (2026-12-09), not run.**
`utils/output-truncation/src/lib.rs` and `utils/string/src/truncate.rs` kept
the announced middle cut; `core/src/unified_exec/mod.rs` set
`DEFAULT_MAX_OUTPUT_TOKENS = 10_000` and a 1 MiB retained-output cap. A code
search found a spill-to-file only for hook output, not for exec output; the
search was rate-limited partway, so that is not proof of absence.

What this left of the procedure: reading a required document to its end,
continuing from a refusal's or partial view's offset, character ranges for a
line too large for one read, and sending a long command's output to a file —
the one case where both runtimes discarded text without keeping it.
`design/agents/retrieval.md` was cut to those.
