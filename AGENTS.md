# Agent Instructions for emitsh

Read these files before making changes:

- `VISION.md` - project values, scope boundaries, and what to resist.
- `ARCHITECTURE.md` and `REQUIREMENTS.md` - design and requirements.
- `PLAN.md` - milestone order and exit criteria.
- `CONTRIBUTING.md` - PR title, PR description, and squash-merge rules (single source of truth).

## Rules

- **Human accountability:** A human reviews and owns every change. Do not push directly to `main` or merge PRs without human approval.
- **Never weaken safety to turn CI green:** Do not loosen type bounds, widen a target, drop negative compile tests, suppress verification errors, or silence shell test failures.
- **Respect core boundaries:** Keep portability targets explicit, keep `emitsh-core` free of third-party runtime dependencies, and do not add third-party CLI wrappers to core.
- **Branches vs. PR text:** Branch commits may be informal while iterating. When preparing a PR, write the PR title and PR description per `CONTRIBUTING.md` (they become the squash commit on `main`). Put milestone review checklists and test logs in a PR comment, not the PR description.
- **Verify before handoff:** Run the relevant `sbt` tests and `ci/run-matrix.sh`, and report exactly what ran and what could not run (for example, macOS).
