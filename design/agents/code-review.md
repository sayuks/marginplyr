# Code review: `mattpocock-skills:code-review`

Reviews here run through that skill. It reviews the diff since a fixed point on two axes — Standards and Spec — as parallel sub-agents. This file maps what it expects onto what this repository has.

What may be a finding, and how one is answered, is not here. `design/architecture.md`'s *Answering a review* governs that, for this reviewer and for any other. `AGENTS.md` carries what every invocation has to hand this skill. `SKILL.md` step 4 gives the Standards sub-agent the standards sources and the Spec sub-agent only the spec, so what both need — *Answering a review*, and what *Rounds* below hands a later round — is added to both prompts.

## What is reviewed, and where the record goes

The subject is a diff, so the record goes where the diff is: the pull request. An issue gets a pointer and not a copy — the issue is where the ticket is argued, and a second copy of the record is one more thing to keep in step.

`AGENTS.md` has a branch that ran no review record that, because a missing record reads exactly like a round that raised nothing. #300 merged two test files with no round run and no record; #305, of the same shape, ran one that raised three findings and posted them. Nothing in #300 tells the two apart, and it opened 81 minutes after #299 put the review instructions in the always-loaded closure — so what it was missing was a clause and not the reach to find one. One sentence is the whole record when no round ran, and it is what makes a skipped review a decision rather than the absence of one. An integration that takes [the `start-first` exemption](integration.md#a-start-first-append-conflict) records it as that section says.

A record names the snapshot it read, which is why `AGENTS.md` has the branch pushed and the pull request open before one is written: a SHA on an unpushed branch resolves for nobody. #280's review was posted to the issue while its branch was still local, so every SHA in it cited a commit no reader could open, and the record had to be moved (PR #286). For the same reason, rebase before the review and not after — a rebase rewrites the SHAs a published record already named.

Once a review snapshot or review record is published, the branch history it names is immutable. Do not use `git commit --amend`, rebase, or a force-push after that point; put every follow-up change in a new commit and push it normally. If an exceptional rewrite is unavoidable, first invalidate every review record for the superseded history in the pull request. After the rewritten branch is pushed, capture its new pushed SHA, rerun every required review round against that snapshot, and only then publish a replacement record that names it. A record for the superseded history never carries over to the rewritten branch.

Use the fetched main SHA pinned by the
[integration assessment](integration.md#check-the-current-base) as the skill's
fixed point for both review axes. `git diff <base-sha>...HEAD` compares HEAD
with its merge-base with that revision. A fetch need not advance the local
`main` branch: using that stale name after importing newer main commits can
include their changes in the review. Record the base SHA and reviewed HEAD.

What the record carries is small, because most of a review is recorded by what it produced. A finding answered in code is recorded by the code and by the test that fails without it; one answered in prose is recorded by the diff that changed the prose. Restating either is a second copy nothing compares against the first, which is what *Code comments* in `AGENTS.md` refuses for a comment, on an argument that does not stop at comments.

So the record says what the round raised and what became of each finding, and stops; a [private defect](triage.md#which-defects-are-fixed) is told to the maintainer and left out of it; *Rounds* adds what a review's last round records. What a disposition needs beyond that is decided by its kind, and every kind already has a home:

| the disposition | what records it |
|---|---|
| fixed in code | the commit that names the finding, and the test that fails without the fix |
| fixed in prose | the diff that changed the prose |
| rejected, where a test, a comment, or a runnable command already answers it | that test, comment, or command |
| an alternative weighed and rejected | *Considered options* in the ADR holding the decision it would have changed |
| a premise measured false | a dated note under `investigation/` |
| a site deliberately left alone | a comment at the site, or the ADR that leaves it |

The table is what the second column of a ledger's entries turned out to be. `design/review-dispositions.md` recorded review dispositions for a second time until #288 retired it: of its thirteen rejections, nine pointed at a test, a command, an issue, or a comment rather than holding anything, and of the rest, one moved to the site it was about and one was about a helper that no longer exists. Nothing there routes anywhere the table does not, which is why the file has no successor and this section is not one.

## What the skill looks for, and what is here

| The skill looks for | Here |
|---------------------|------|
| `docs/agents/issue-tracker.md` | `design/agents/issue-tracker.md`. `docs/` is altdoc's generated site — gitignored, no tracked file — so do not run `/setup-matt-pocock-skills`: it would write into what the next site build deletes. |
| `CODING_STANDARDS.md` or `CONTRIBUTING.md` | `AGENTS.md`. Pass the sections the diff reaches, not the file. |
| a spec found by searching | Pass the issue number or a path as an argument. |
| the Fowler smell baseline | Written for OO. This package is functional R with S3, so several of those smells have no site here. They arrive as judgement calls and are dispositioned as any finding is. |
| standards that tooling already enforces | The `verify-*.R` scripts, `lint.yaml`, and `document.yaml`. `AGENTS.md` names what each fails on. |

The diff also carries generated files — `man/`, `NAMESPACE`, and `README.md` — which `document.yaml` regenerates and checks against their sources. They are outside the review.

## Rounds

Before the first round, read the comment lines the branch adds to R code and workflows, which `git diff <base-sha>...HEAD -- '*.R' '*.yaml' | grep -E '^\+[[:space:]]*#'` lists, and delete each sentence that *Code comments* in `AGENTS.md` does not call for. Outside roxygen, what a function returns, when it gives `NULL`, and who calls it or how often is read from the code. On #2164, #2166, #2167 and #2169, 54 of the 66 Important findings on the Standards axis were answered in prose alone.

Every round reviews the whole diff since the fixed point, not the commits since the last round. The skill starts its sub-agents with fresh context, so a round is one call of it. Each reviewer's prompt is [`reviewer-brief.md`](reviewer-brief.md) with its fields filled.

A reviewer whose turn has ended while a command it started is still running is waiting on that command, not stalled. Until its report arrives, the coordinator sends it no message, stops nothing of its and does not collect its result; where it has to ask, it asks for status and not for a stop. On #2022, round 13's Spec reviewer abandoned a run on a message sent while it waited, which #2027 measured.

From the second round on, the call also hands the reviewer the findings earlier rounds settled, each with the evidence its answer landed with. One is raised again only when that evidence measures wrong.

A finding is Important or a Nit, within what *Answering a review* in `design/architecture.md` lets a finding be. It is Important when, measured at the reviewed SHA, the change behaves wrongly for a documented call, or in one of the two kinds fixed however the call is written ([*Which defects are fixed*](triage.md#which-defects-are-fixed)), or, in a test, a tool or CI, for an input it accepts, a test does not fail without what it claims to cover, an Acceptance item of the spec is missing, or a document or comment the change adds or edits states something false, breaks a rule another document states, or lacks what one requires of it, or one it does not edit states something the change made false. A finding of more than one kind is Important when any of its kinds is. Every other finding is a Nit, one about the outcome of a rare form included, whatever the merge-base returned for it, and so is one about a document the change neither touches nor makes false, which becomes a ticket: it is dispositioned in the round that raised it, and it does not start another. A Nit about wrong behaviour is not repaired in the pull request: it goes through [*Separate defects*](local-checks-waiting.md#separate-defects).

A round whose Important findings are all false sentences, each answered by deleting the sentence and nothing else, counts as raising none, unless a repository document requires the sentence; its record lists the deletions as unreviewed. Narrowing a sentence's scope rewrites it, and a rewritten sentence is a new claim for the next round to measure. On #1932, rounds 20 to 25 each raised a sentence the round before had written or narrowed to answer a finding.

Rounds stop at the first that raises no Important finding, unless [*Reference tickets*](implement-spec.md#reference-tickets) calls for another. From the third on, a round that raises one has it answered as in any round, and the record says the review did not converge and lists each fix no round has reviewed. The coordinator then takes the first of these that applies, asking the maintainer only where *Which defects are fixed* does, and the record gives the choice and its reason:

1. **Revisit the approach**, when an Important finding of wrong behaviour is on what an earlier round's fix changed, or *Reference tickets* calls for it: rebuild the mechanism, narrow the change, or split the pull request. What is rebuilt or narrowed gets another round. A split stops the review of what it leaves, which goes on to be marked ready. An Acceptance item given up stays open in a ticket, and the pull request does not close it.
2. **Another round**, when a fix no round has reviewed changes behaviour beyond the case its finding measured.
3. **Stop as it stands**, otherwise. The pull request goes on to be marked ready as a converged one does, and merging it still takes the maintainer's approval.

The request that starts a review can make that choice in advance, and each record then cites the request as the reason. Any other commit after the last round, a Nit's fix among them, is unreviewed too, and the record says so.
