# Retrieval with existing tools

A tool's output can arrive short of the source. What Claude Code and Codex did
on 2026-12-10 with an oversized read or command output, and which losses they
kept no copy of, is recorded in
`investigation/existing-tool-retrieval-demonstration-2026-11-04.md`'s
2026-12-10 revisions.

- Read a required document to its end; a search hit or a summary is not a
  read. When a read is refused or returns part of the document, read the rest
  in ranges, from the offset it names where it names one, until no gap remains.
- Read a line too large for one read in character or byte ranges, for example
  `substr()` over `readLines()`.
- Send a command's output that may be long to a file outside the submitting
  worktree, then read or search the file rather than what the tool displayed.
- Read a session log (JSONL) by parsing it locally with `jsonlite` and showing
  only the fields asked for; one raw line can carry an oversized payload.
