# Security

A generated script must never run text from outside as a command.
If you find a way to make one do that, or anything else that puts the users of a script at risk, please [report it privately](https://github.com/prodeveloper-ai/emitsh/security/advisories/new) and not in an issue.

A useful report has the Scala code, the generated script, the shell with its version, and the input that does the harm.

emitsh is a pre-release: fixes go to `main`, and there are no older versions to repair.
What emitsh does not promise is listed in [docs/refusals.md](docs/refusals.md), for example what raw shell code does.
