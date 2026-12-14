# Parallel development and serial main integration

Branches, reviews and CI run in parallel. The additional required status
`main-integration-admission` admits the oldest ready PR targeting main. A
candidate must be open, non-draft, approved, mergeable without conflicts, have
passing results for every independent required check on its exact head, be up
to date with main, and have no unresolved review conversation. Protected main
refuses a PR that is behind or has an open conversation, so such a PR must not
hold the slot.
Missing, pending or failed requirements do not occupy the slot. Other PRs can
continue their work and checks while one candidate is admitted.
PRs sharing a commit head require consolidation because a commit status cannot
distinguish between them. Non-main dependency branches retain their own policies.

The metadata-only controller runs from **main** on every trigger, in one
non-cancelling Actions concurrency group. Its triggers are a push to main, the
completion (`workflow_run`) of each workflow that publishes a required check,
manual dispatch and the schedule. It does not use `pull_request_target`: since
2 December 2026 GitHub blocks that event on public repositories unless an
Actions event policy allows it, and every such run failed at startup. It never
checks out or executes a PR head, approves reviews, merges PRs, changes branch
protection, or reports a quality test as passed. It revokes other admissions before
granting one, compares fresh head/base/queue/policy observations, and fails closed on an
incomplete observation or status write. Repeated observations do not repost an
unchanged status. Push-to-main and a five-minute reconciliation repair missed or
coalesced events. GitHub scheduling is not a five-minute availability guarantee.
When main or the queue moves during a reconciliation, the controller withholds
the candidate and repeats the whole reconciliation from a fresh observation, up
to three times; any other error ends the run without a retry.

No trigger reports a review. An approval given after a head's checks have
finished is observed at the next trigger: another check workflow completing, a
push to main, the schedule, or a manual dispatch of this workflow. A list of
workflow names in `workflow_run` must be kept in step with the workflows that
publish required checks; `scripts/test-merge-admission.py` checks the current
five.

The expected check names come from live classic protection and applicable
rulesets, not from whichever checks have reported. The controller ignores its
own status when assessing readiness. For a repeated check, only the latest
observable result from the same provider, workflow and event supersedes an
older result; a pending attempt or ambiguous tie is not a pass. App-bound
ruleset checks require matching provider evidence. GitHub still enforces the
effective branch policy at merge time.

Main must continue to enforce strict up-to-date checks, stale-review dismissal,
independent approval, conversation resolution and every existing required check.
The admission is an extra scheduling condition, not release evidence. Strict
base protection rejects an admitted head if main advances after observation.
Only GitHub can atomically enforce that final branch update; this script does not
claim a cross-API transaction or protection against a repository administrator
deliberately changing settings/statuses. Other writers should leave source PRs
open until their successor is merged and verified; no source auto-merge needs to
be disabled merely to protect the integration slot.

Inspect without writing:

```sh
python3 scripts/merge-admission.py
python3 scripts/test-merge-admission.py
```

For a fresh installation, validate these sources/tests and arrange independent
review before adding the controller's context to the existing required checks.
Keep a copy of the existing protection and plan for a merge pause while the
install is completed. The controller requires that its context already appear in
live protection before publishing admission statuses. Bootstrap grants only a
scheduling slot; independent approval and every existing quality gate must still
pass before the implementation can merge. While a temporary bootstrap controller
owns reconciliation, set repository variable `TDF_INTEGRATION_BOOTSTRAP_ACTIVE`
to `true`. Once the exact reviewed controller and workflow reach main, stop local
status writes, set that variable to `false`, and dispatch the main workflow.
The variable fences the hosted job during this handoff; never run competing
local and hosted status writers. The controller needs
only repository metadata reads and commit-status writes. Keep the status issuer
compatible with both the bootstrap operator and the GitHub Actions token.

If the workflow is unavailable, merges fail closed while development continues.
Repair/rerun the main workflow. A deliberate retirement of this mechanism must
remove only this scheduling context under a reviewed policy change, preserving
all quality/review checks; do not use removal to waive a failing candidate gate.
