# Main compatibility and conflict resolution

## Check the current base

Before invoking either Review-ready scope, before opening a pull request and
again before merging it, fetch remote `main` and pin the revision assessed
together with the branch HEAD. This is agent preparation; the runner's
baseline does not perform it:

```sh
git fetch origin main
base_sha=$(git rev-parse refs/remotes/origin/main)
branch_sha=$(git rev-parse HEAD)
git merge-tree --write-tree "$base_sha" "$branch_sha"
```

Run it on the commit the record will name. A `branch_sha` that
`git merge-base --is-ancestor "$branch_sha" "$base_sha"` accepts holds no
commit of the branch, and its clean merge assesses nothing.

`FETCH_HEAD` is not read: every agent in the worktree writes it, so another
agent's fetch can leave it naming a pull request instead of `main`.

Read main's full tier with the fetch, because a pull request runs it only
when labelled
([Tiers and path filter](../../tools/ci-queue.md#tiers-and-path-filter)):

```sh
gh run list --branch main --event push --limit 4 \
  --workflow R-CMD-check.yaml --json headSha,status,conclusion
gh run list --branch main --event push --limit 4 \
  --workflow release-matrix.yaml --json headSha,status,conclusion
```

A failed run at or before `base_sha` with no later success is a defect on
main, unless its only unsuccessful jobs ran no step. Find the issue that
tracks a defect or file one before integrating, and say in the record whether
the branch touches what failed. Rerun only the newest main run of a workflow:
a rerun of an older one joins the same concurrency group and cancels the
newest, as a rerun at `dc751f5e` cancelled the `R-CMD-check` of `5951975e`.

Stop if fetching or resolving either revision fails; a stale local `main`
does not establish compatibility. `merge-tree` examines the prospective merge
without changing the index or working tree. Inspect its output and exit status:
conflicts need resolution, and an execution error leaves the assessment pending.
A clean tree merge alone does not establish semantic compatibility. Inspect
both sides' changes since their merge-base, including adjacent contracts,
specifications, issues, commits and affected tests. Determine whether their
combined behavior requires adaptation or focused verification.

Record the fetched base SHA, branch HEAD, conflict and semantic assessment,
evidence, and integration decision in the work record. For `merge-tree`, record
the clean-or-conflict outcome and exit status rather than the raw tree OID it
prints; `tools/check-outbound-text.R` rejects a tree OID because it names no
commit. Keep the preparation outside the submitting worktree; publish it on the
PR when available. Fetch
again and reassess if the base advances before integration. A later branch HEAD
also needs a new assessment; an earlier pair of SHAs does not cover it.
Before PR publication or merge, fetch and compare the base/HEAD pair with the
recorded assessment. Reuse its conflict and semantic judgment when both SHAs
are unchanged; reassess when either changes.
Complete required integration and commit its result before submitting that
revision to Review-ready. If only main advances and the branch remains
compatible without modification, reassess the new pair; the unchanged branch
SHA retains its own applicable check evidence.

## Decide whether to integrate

Being behind `main` alone requires no merge or rebase. If the changes are
compatible and neither integration nor repository up-to-date requirements
demand it, record that conclusion and proceed with the branch unchanged.
Integrate when needed to resolve conflicts, adapt interacting changes, or
satisfy an actual repository requirement; state which need applies.

Choose the integration method under
[the published-history policy](code-review.md#what-is-reviewed-and-where-the-record-goes).
After a review snapshot or record is published, use ordinary follow-up commits,
including a merge commit where needed. An unavoidable exceptional rewrite
follows that policy's invalidation and fresh-review procedure.

## Resolve intent

For each conflict, establish what each side intends from the relevant
specifications, issues, commits and tests. Resolve autonomously when those
sources establish the intended result, preserving both sides' compatible
intent. For example, adapt an added validation to a renamed function when the
contract and rename are established. Record what was retained, adapted or
omitted and why, with the evidence that supports each decision.

When the branches demand incompatible behavior, or the evidence cannot
establish the intended result, present the alternatives and consequences and
obtain the maintainer's decision before choosing behavior. Deleting versus
retaining data, or preserving versus removing an old API, are specification
choices when neither result is already established. Keep that resolution
pending while doing independent work. A choice of `ours` or `theirs`, clean
conflict markers, or passing checks cannot decide the specification.

## Verify and review the resulting revision

Inspect the resolution diff against both parents (or the corresponding
pre-integration revisions) and inspect affected behavior. Account for both
sides' intent even where Git merged text automatically. Commit the resolved
result, then apply [Local checks](local-checks.md) to that revision: its scope,
clean-commit boundary, retained execution handle, bounded investigation,
outcome record and SHA freshness remain authoritative. A pre-integration pass
does not certify the later HEAD.

Review the resolution under [Code review](code-review.md), including
[Answering a review](../architecture.md#answering-a-review). If a conflict is
found after a review record was published, preserve that history, add the
resolution in follow-up commits, and review the resulting SHA under
[Rounds](code-review.md#rounds): the whole diff from the fixed point, with
the findings already settled handed over. While the review is running this
is its next round; once it has converged, a new review starts at round 1, and
one that did not converge waits for the maintainer, as *Rounds* says. Keep
the earlier record's revision explicit. Neither review is owed when
[a `start-first` append conflict](#a-start-first-append-conflict) is the whole
of the resolution.

Before merging, repeat the current-base assessment above and ensure the
resulting revision has the applicable verification and review evidence. Under
the exemption below, the applicable review evidence is the earlier converged
record, which stays tied to its own SHA, together with the exemption record.
Merging into `main` still requires normal maintainer approval and required CI;
authorization to resolve a conflict does not bypass either gate.

### A `start-first` append conflict

Two branches that each add a test file both append to the last line of
`DESCRIPTION`'s `Config/testthat/start-first`, as
[the preregistration specification](../specs/review-ready-preregistration.md)
requires, so the second to merge conflicts. The review of that resolution is
not owed when all of these hold:

1. Every conflicted path is `DESCRIPTION`, and every conflict hunk lies within
   `Config/testthat/start-first`.
2. The resolved list equals main's list at `base_sha`, unchanged, followed by
   the branch's entries absent from main's list, in native discovery order.
   This equality is what establishes that main's order is kept. A branch that
   deletes or renames a test file does not keep main's list unchanged, so it
   falls outside.
3. `tools/verify-test-priority.R` passes on the resolved revision. It checks
   membership and that native dispatch follows the list, not that main's order
   survived the resolution, so its pass does not establish condition 2.
4. The current-base assessment's semantic judgment of main's changes against
   the branch's, which [*Check the current base*](#check-the-current-base)
   already requires, is recorded. It found no interaction needing adaptation or
   focused verification, or it found one and the focused verification was run
   and recorded in the assessment, not left to a review round. An interaction
   that needs the branch's code adapted puts the integration outside the
   exemption.

A conflict on any other path or any other `DESCRIPTION` field, or a resolution
that reorders main's entries, is outside the exemption.

The exemption leaves the committed result's full Review-ready in force, because
it is owed to main's code entering the branch and not to the resolution. It
also leaves the pre-merge reassessment, maintainer approval and required CI
unchanged.

The record states that the exemption was taken, which is the sentence
[*What is reviewed, and where the record goes*](code-review.md#what-is-reviewed-and-where-the-record-goes)
asks of a branch that ran no review. It carries the base SHA, the branch SHA
before integration, the resolved revision's SHA, the expected and the resolved
list or a statement that they compare equal, the verifier's output, and a
pointer to the semantic assessment.
