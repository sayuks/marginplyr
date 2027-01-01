# Pull-request preparation: `pr`

Use `pr` to write the body and `mattpocock-skills:code-review` to conduct the
separate review. Keep the skill's `Summary`, `Evidence`, and `Merge Danger`
sections. This guide maps their contents to repository-owned decisions.

Apply the NEWS policy below when preparing or reviewing a change.

## Sources to apply

| Subject | Authority and application |
|---|---|
| Vocabulary | [Domain docs](domain.md) maps the skill's `GLOSSARY.md` to [`CONTEXT.md`](../../CONTEXT.md). Use that vocabulary without creating another glossary. |
| Verification | [Local checks: Boundary and scope](local-checks.md#boundary-and-scope) owns the repository entry, clean committed worktree, scope judgment and revision freshness. [Recording the outcome](local-checks.md#recording-the-outcome) owns the verification record. Before/After evidence supplements that record. |
| Runner operation | [Setup and invocation](../../tools/review-ready-runner.md#setup-and-invocation) owns the `--scope`/`--reason` interface, checkout updates and retired-CLI policy. |
| Review | [Code review](code-review.md) owns the Standards/Spec axes, comparison against the merge-base with `main`, and pushing the branch and opening the PR before publishing its review record. Apply [Answering a review](../architecture.md#answering-a-review) when evaluating findings. |
| Published history | [What is reviewed, and where the record goes](code-review.md#what-is-reviewed-and-where-the-record-goes) owns ordinary follow-up commits and, for an unavoidable exceptional rewrite, invalidation and fresh review records. |

## NEWS and contributor credit

Record changes that affect how people use or understand marginplyr in the
current version section of `NEWS.md`. Purely internal changes and minor edits
may omit a bullet.

Before the first release — while `DESCRIPTION`'s
`Config/marginplyr/cran-status` reads `unpublished` — that section is instead
a short summary of what the first release offers, written for a reader who
has never used the package. A change edits the summary bullet whose
statement it alters, or adds a grouped bullet for a capability the summary
does not yet cover; it adds no bullet describing behaviour before the change.
Development history stays in git and the issue tracker. Per-change bullets
begin with the development section `tools/cran-release.md` adds after
publication.

Before the first review round, run each Margin verb call a bullet says changed
at the merge-base and at the head: for every name and backend the bullet lists,
under `.by` and under `rollup()`, and, for a column it names, once as a grouping
column and once as another column. Then have the bullet name the calls whose
result changed and each condition that decided it; a sentence about a wider
class of calls needs calls of that class beyond its examples run too.
`tools/hunt/regression-sweep.R` compares returned values and failures. It does
not list an error whose message alone changed, so compare those messages
directly. On #2173, two review rounds each raised a sentence covering columns
or names the merge-base already handled.

A bullet you add for a call that no longer returns also gives the call to write
instead, which you ran, or says that there is none. A rare form
([*Which defects are fixed*](triage.md#which-defects-are-fixed)) gets no bullet of
its own. Where it returned in the last CRAN release and now returns another
value or is refused, add its issue to the bullet that groups such forms in that
section, or write one that names the kind of form and the call to write
instead. Where it only stopped failing, write a bullet only to credit a
contributor.

Credit PR authors absent from `DESCRIPTION`'s `Authors@R` with `(@handle, #PR)`
before the final period. Listed authors may omit their handle; keep the
related issue or PR number. Additional reporter or reviewer credit is optional.

Complete and commit required NEWS entries before Review-ready. If a PR number
is needed, open a draft PR first. Later edits follow
[revision freshness and scope][local-scope].

Check NEWS necessity and contributor credit during preparation and review;
no additional NEWS CI gate is required. Follow the
[Tidyverse NEWS guide][news-guide].

## Body and comments

Put the smallest suitable diagram, diff sketch or tree in `Summary`. Put
concrete Before/After evidence in `Evidence`, followed by links to two PR
comments: the verification record and the review record. Keep Door and Blast
Radius in `Merge Danger`.

Name the revision in each record. Update the body links when a new record is
published, keeping the old record's revision explicit; a body edit gives no
later SHA the coverage of an earlier check or review. Detailed records belong
on the PR. An implementation issue receives a pointer to the PR rather than a
second review record, as [Code review](code-review.md) requires.

The following arrangement is illustrative only. Angle-bracket fields are
placeholders, and none of the example describes completed checks or reviews.
Replace every field with observed evidence, or say that it is pending. Use
actual PR-comment permalinks in the published body.

### Illustrative body

````markdown
## Summary

```diff
 AGENTS.md
+  -> design/agents/pr.md -> domain, verification and review authorities
```

Closes #<issue>.

## Evidence

- **Before:** <observed gap or failing command, with revision>
  **After:** <observed change or passing command, with revision>
- Verification: <permalink to verification comment for submitted SHA>
- Review: <permalink to review comment for reviewed SHA>

## Merge Danger

**Door:** two-way

<Why this example can be reverted. Choose one-way when applicable.>

**Blast Radius:** documentation

<Affected workflows or readers. Use the actual change's scope.>
````

### Illustrative verification comment

Start this from the invocation's `record.md`, which the runner writes into the
artifact directory with the lines it owns filled in, and fill the rest under
[Recording the outcome](local-checks.md#recording-the-outcome). The runner
holds a copy of these line labels, and a test compares the two.

```text
Review-ready
Submitted SHA: <40-character SHA>
Scope: <source or full>
Reason: <concrete reason for this scope from the diff and its effects>
Comparison baseline/target SHAs and basis: <immutable cumulative range>
Consumers/effects and change-specific checks: <evidence and results>
Repository contract consistency (workflow, review dependencies and patch leftovers): <outcome>
Test dependency-declaration scan: <outcome>
Required optional test Suggests presence/version: <outcome>
Roxygen regeneration and committed-source consistency: <outcome>
Package spelling: <outcome>
jarl check .: <outcome>
Package-aware lintr after pkgload::load_all(): <outcome>
Heavy verification: <use the applicable branch below>
Terminal outcome: <exit status or timeout/cancellation outcome>
Execution handle: <retained invocation identity>
Artifact directory: <worktree-root>/.review-ready/runs/<run-id>/
NOTE dispositions: <each NOTE and its disposition, or none>
```

For `full`, fill Heavy verification with the source-tarball build/check outcome
and its ERROR/WARNING/NOTE counts, including the complete suite and snapshots.
For `source`, fill it with the exact omission:
`package build/check, complete suite and snapshots omitted`.

### Illustrative review comment

Use [Code review](code-review.md) for the record and its dispositions. Keep the
two axes visible, including when both have zero findings:

```text
Reviewed SHA: <40-character pushed SHA>
Comparison: git diff <main-ref>...<reviewed-SHA> (merge-base with main)
Standards: <findings and disposition/evidence for each, or zero findings>
Spec: <originating issue/spec; findings and dispositions, or zero findings>
```

If no review ran, replace that example with an explicit statement:
`No code review ran for <SHA>.` A verification pass is not a review record.

[news-guide]: https://style.tidyverse.org/news.html#in-development
[local-scope]: local-checks.md#boundary-and-scope
