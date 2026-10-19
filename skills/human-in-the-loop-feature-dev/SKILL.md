---
name: human-in-the-loop-feature-dev
description: Develop features, refactors, or migrations through small reviewed checkpoints with human feedback, behavior tests, visual comparison, and two independent code reviews. Use when the user asks for incremental feature development with human review, checkpoint-based implementation, or a portable handoff to another coding agent. Also supports planning and resuming this work.
---

# Human-in-the-Loop Feature Development

Follow the checkpoint workflow described in [Shopify's Helix article](https://shopify.engineering/helix).
Build a small slice, test its behavior, compare its appearance with the reference,
have two independent agents review it against the architecture, then incorporate
engineer feedback and commit. Grow the next slice from accepted work.

This skill replaces `helix`, `loop-plan`, `loop-execute`, and `checkpoint-gates`.
Existing LOOP files remain usable handoffs; preserve their intent and completed work.

## Scope and authorization

- A request to **plan** produces a proposal. Implement only when execution is also
  requested. A request to **hand off** produces a portable snapshot for another
  agent. A request to **execute/resume** continues the remaining authorized scope.
- Use the review workflow below when the user requests incremental implementation
  with human review or checkpoint-based feature development. Skill discovery alone
  does not add approval stops or other requirements to an ordinary task.
- Engineer approval of the plan and each checkpoint is the default. Honor existing
  approval and its scope: an instruction to execute the whole plan, keep going, or
  complete specified checkpoints without stopping enables autonomous advancement
  for that scope. Do not ask for the same authorization again.
- Autonomous advancement retains behavior, visual, and both code reviews. It does
  not authorize extra product scope, publication, deployment, or external messages.
- Follow the user's acceptance criteria and repository requirements. Measurements
  remain information unless the user made them acceptance conditions. Do not add
  performance thresholds, compatibility promises, or additional decision gates.
- These instructions do not install runtime enforcement or stop hooks. Use actual
  host tools; never claim unavailable tooling or a self-review is an independent review.

## Start from the reference

Inspect the request, current VCS state, relevant source and tests, architecture
docs, and applicable instructions. Preserve unrelated changes. For a migration,
read the source implementation and inspect its running UI when available. For
new work, use the supplied designs and product requirements. For a refactor, use
existing behavior and the requested architectural change. Record missing runtime
access as a limitation rather than claiming to have observed it.

Keep the requested mechanism as well as its visible result: relocating a special
case does not implement a requested general abstraction. Current user corrections
and existing authorization take precedence over stale handoff text. Documented
architecture and UI guidelines give reviewers a concrete standard; locate them
and resolve missing decisions from source or the user rather than inventing rules.

## Propose small checkpoints

Use the host's built-in plan mode when available. Present a short sequence of
checkpoints the engineer can understand at a glance. Prefer a screen skeleton,
then one small section or interaction, then further sections as earlier decisions
are accepted. For cross-layer work, choose the smallest useful path through the
layers; include preparatory work when it enables that path. Do not impose a fixed
models-then-storage-then-UI sequence or a file/commit count quota.

Keep the sequence in the working conversation or an existing plan. Detail the
active checkpoint's behavior cases and visual scope as needed; expand later slices
as the work develops. Read the relevant reference directly instead of replacing
it with an exhaustive generated specification. No ledger, checkpoint ID scheme,
fixed template, or per-checkpoint document update is required.

A plan-only request ends with the proposal. When the plan is intended for another
agent, write a [portable handoff](#portable-handoffs). Reuse existing LOOPs and plans
without a format-conversion prerequisite. For execution, obtain plan approval only
when it is not already covered by authorization.

## Execute one checkpoint

Take the next eligible checkpoint and implement its scoped outcome against the
reference using the repository's architecture and patterns. Use the following
gates in order. Correct failures within scope and repeat affected checks. Do not
advance past a failed required gate by weakening its
criteria or relabeling it as passed. If a capability or decision is unavailable,
record the exact blocker and continue independent work where possible; a truthful
progress report may end a turn with unfinished gates.

### 1. Behavior

Have a separate agent derive user-facing integration cases from the relevant
reference and requirements when delegation is available. Give it source access
and the checkpoint scope so cases do not merely encode the implementer's choices.
If test-author delegation is unavailable, derive the cases directly and disclose
that limitation. Cover meaningful error paths and boundaries as well as success.

Exercise the same state and actions used by the product. Prefer an existing CLI
or headless adapter when it reaches those paths; do not build a new test facade
for every task. Use unit tests for pure logic and regression tests where appropriate.
Follow repository TDD requirements; this workflow does not mandate red-green-refactor.
Every relevant case must pass. Record the command, observed outcome, and which
behavior it exercises. An old suite passing alone does not demonstrate new behavior.

### 2. Visual comparison

For UI work, capture reference and implementation in matching states and viewports.
Give a visual reviewer both captures and the checkpoint's implemented scope.
Use a capable vision model through available tooling; Shopify's choice of Gemini
does not imply that a Gemini tool exists in this host.

The reviewer reports differences with location, severity, and an actionable
description, considering structure, spacing, alignment, typography, and proportions.
Scope the comparison to the current slice: a skeleton is not missing every later
section. Mismatched states or captures are `INVALID`; recapture before judging.
Treat differences fixable in code as findings to resolve unless the engineer has
accepted a deliberate deviation. Avoid arbitrary pixel thresholds. DOM assertions
can supplement screenshots but cannot establish visual equivalence alone.

For a TUI, compare rendered terminal states at matching dimensions and exercise
the affected terminal interactions. For logic-only work, record that visual review
is inapplicable. If a required capture or visual reviewer cannot run, report that
specific gap rather than substituting an unobserved pass.

### 3. Two independent code reviews

Launch **two context-isolated reviewer agents**. Give each the requirements,
reference anchors, applicable architecture/UI guidelines, owned diff, and relevant
tests. Exclude the implementation conversation, the author's defense, and the
other reviewer's conclusions. Ask for concrete defects, violated requirements or
architecture, and reproducible failure scenarios; reviewers do not edit code.

Resolve each finding with a fix, evidence that it does not apply, or an engineer's
explicit decision about the requirement. Do not dismiss findings merely to advance.
Run affected behavior tests after fixes and repeat visual comparison when visible
output changes. Have both reviewers re-examine the resulting revision; continue
until both approve it. A review of an older diff does not approve a changed one.
If independent agents are unavailable, record Gate 3 as unavailable; do not silently
substitute a single critic, author self-review, or a fabricated verdict.

### 4. Engineer feedback

Present the outcome, a focused diff summary, behavior results, visual evidence,
and both reviewer verdicts. Link available logs and captures from the response;
keep artifacts where the tools already store them. The engineer should be able
to inspect the code and running result.

Use the existing approval mode. In the default mode, wait for checkpoint
approval. In an authorized autonomous batch, record that approval was delegated
for this scope and continue without another confirmation. Engineer corrections
return to implementation and the affected gates; approval of an earlier revision
does not excuse a later regression.

## Commit, learn, and continue

End each accepted checkpoint with a focused commit under repository conventions,
staging only owned changes. Honor explicit no-commit instructions and record that
exception. Push, PR, merge, and deployment follow their existing authorization.
Archive the behavior results, visual comparisons, and reviewer verdicts with the
checkpoint so an autonomous run leaves reviewable evidence and, when authorized,
a series of commits.

Keep useful review feedback and engineer corrections in working context or the
project's existing learning store, with context and the remedy. For long runs,
an optional small checkpoint journal can preserve outcomes and unfinished work
across unexpected interruptions; do not require one or continually rewrite a
comprehensive ledger. Keep task-specific feedback scoped to that task; do not turn
it into a universal rule or rewrite `AGENTS.md`. Write account-level memory only
when the user explicitly requests it. Apply relevant accepted feedback in later
checkpoints and reuse approved code.

Continue through all authorized unfinished checkpoints. A commit, turn boundary,
or compaction does not complete the assignment. Use current source, VCS, and any
provided handoff or plan to resume. Reuse evidence still valid for unchanged code
and refresh affected evidence after edits. If evidence contradicts the chosen
architecture, record the failed assumption
and exact design question; resolve routine details independently and request a
decision only when it is actually missing. Report completion, the user's stopping
boundary, or an exact remaining blocker without inventing another approval step.

## Portable handoffs

When transferring a plan or unfinished work to another agent, host, or machine,
generate a compact Markdown snapshot at the user's path or a sensible repository
location. Write it at transfer time; it is not a file to maintain after every
checkpoint. It must be usable with the repository by a different agent that has
neither the original conversation nor this skill installed.

Preserve the requested outcome, consequential decisions and their reasons, scope
and authorization, and where work stopped. Point to the relevant implementation,
actual verification results, unresolved review findings, and remaining work. Give
the receiving agent a useful next action without freezing every later step.
Include the applicable workflow expectations, especially unfinished checkpoint gates,
so continuation does not depend on an installed slash command or private session.
Use as much detail as this transfer needs; there is no mandatory heading order,
metadata schema, or exhaustive field inventory. A plan handoff need not invent
implementation progress or verification results.

Identify the repository and relevant branch/revision, using repository-relative
source references. Describe owned uncommitted work and distinguish unrelated dirty
changes. A branch or commit does not carry working-tree edits: when moving to a
different checkout, include the owned patch and necessary untracked files, or
explain the concrete transfer gap. Do not force a commit or include unrelated work.
Bring essential logs, captures, or other evidence along when they exist only on
the departing machine; otherwise state what the receiver cannot access. Private
session IDs and absolute local paths alone are not portable references.

To resume, read the handoff and applicable repository instructions, inspect the
current VCS state, and check the source relevant to the next action. Reconcile
stale details from actual evidence; reuse verification still applicable to the
same code and refresh affected checks after edits. Preserve existing approval
within its stated scope and continue when authorized. Missing headings, a different
agent, or an older LOOP format do not require conversion, a new plan, or repeated
approval. Ask only for an actual missing decision or permission.
