# ADR 1: Portability targets

- **Status:** accepted; to be completed before version 1 with the measurements behind it.
- **Decision:** version 1 has two targets, `POSIX.1-2017` and `Bash 3.2+`, and no default target.
- **Oracles:** the shells pinned in `ci/shells.tsv`, never ShellCheck alone (`VR-4`, `VR-5`).

The requirements are in `REQUIREMENTS.md`, section 1.
