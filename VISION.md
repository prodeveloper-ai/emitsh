# Vision

`emitsh` exists so that shell scripts people rely on have mistakes caught before they run, stay easy to author and review, and are never owned by the tool.
It serves script authors and maintainers, working on their own or with coding agents, including teams that build higher-level automation on a typed foundation.
It turns typed intent into ordinary, deterministic, trustworthy shell scripts and sourceable libraries that need nothing of the tool present to run.
It owns exactly one thing: translating typed intent into standalone, portable shell in the form the author chooses, ready to run alone or compose with existing shell scripts.

## Core Values

### Mistakes fail before a script runs

By default, a preventable structural mistake fails before a script ever runs, so authors can address problems before execution.
Where shell semantics are ambiguous or surprising, the tool protects the author by default through faithful modeling or refusal, never emits a silent guess, and respects an explicit, visible opt-out into raw or unverified target semantics.
Real-world shell scripts set the benchmark: within what a target claims to cover, complex logic stays practical to represent faithfully, test, and verify without fragile workarounds.
Generated scripts do not introduce hidden runtime behavior or silent workarounds; any protective defaults stay lightweight, documented, predictable, and controllable by the author.
Catching mistakes upfront demands more rigor than writing plain shell; safety comes before authoring ease and faster adoption, because trustworthy scripts earn lasting adoption.

### Readability

Both typed source and generated shell stay clear, deterministic, and diff-friendly for humans, whether authored by hand or with coding agents.
Authoring reuses existing developer tooling and standard editor feedback rather than inventing a bespoke environment.
Within type-safety boundaries, typed intent stays direct and predictable to author by hand or with coding agents, without unnecessary ceremony.
When safety collides with readability or authoring ease, safety wins unless the author writes an explicit, visible opt-out.

### Honest portability

Every script and library declares its portability target explicitly; there is no silent default target.
The tool states each generated output's portability promise plainly, and that promise never widens in silence.
Authors choose the target their environment demands, from strict portable POSIX for shared libraries and minimal environments to richer shell dialects, and the tool never leaks constructs outside the chosen target.
Compatibility flows one way: libraries targeting a stricter shell compose cleanly into scripts whose target includes it, while richer or incompatible constructs never enter a stricter script.
Portability boundaries stay explicit and honest even when a silent default target or silent mixing would feel easier or win adoption faster.

### Users own the emitted shell

Generated output is ordinary, readable, deterministic shell that runs with no target-machine runtime and no obligation back to the tool.
Leaving is a normal outcome: a team that stops using the tool keeps every script it shipped and maintains it by hand.
Authors keep control over what is emitted and how it is shaped so generated scripts and sourceable libraries integrate incrementally into projects that have not adopted the tool.
People who never use the tool can still read, review, and source what it produces as ordinary shell.
`emitsh` does not require extra software on target machines, emit unreadable shell, insert long workarounds without author choice, or force teams to rewrite existing scripts all at once.
After generation, authors are free to edit or post-process the output with external tools.

### Candor and humility

Candor and humility guide how the project documents its work, communicates with users, and defines its boundaries.
`emitsh` states plainly what it verifies, where static guarantees stop, and what stays the author's responsibility.
Every feature left out on purpose is recorded with its reason so a reader can tell a deliberate refusal from an unbuilt gap.
Scope boundaries stay explicit so human contributors, working directly or delegating to coding agents, can judge what belongs without guessing.
Claims stay smaller than the tool, refusing hype even when bolder promises would win users faster.

## Envisioned Future

The ten-year goal is for `emitsh` to become the normal way careful teams author serious, portable shell scripts.
The summit is observable: typed source is routinely committed and maintained across major open-source repositories to generate standalone, trusted scripts for running and distribution, and hand-written shell for critical work is the exception that needs a reason.
Coding agents and human engineers write typed intent inside ordinary workflows, and humans read, review, and change that typed source easily, shipping reliable scripts faster than debugging plain shell by hand.
People who inspect or audit generated scripts read them as ordinary shell, without needing to run or know the tool that wrote them.
Operators run those same scripts on machines that provide only the shell each script targets, needing no knowledge of the tool that produced them.
Teams with existing shell codebases represent real scripts in typed intent, test script logic reliably, verify migrations against legacy behavior, and source generated libraries from unmigrated projects one step at a time.
Teams pick the portability target their scripts require, from strict portable POSIX to richer dialects, while maintainers turn away silent target leakage by pointing to explicit targets or documented refusals.
Shared libraries target the strictest portable shell their logic allows, composing cleanly into scripts for both minimal environments and richer dialects without fragmenting the ecosystem.
Above this foundation sits an ecosystem of independent command libraries and higher-level automation that compose in one script without colliding.
Human contributors extend the project and its ecosystem reliably, working directly or delegating to coding agents while staying responsible for every submitted change, because the project states clearly what it supports and what it refuses.
Even if the generator disappears, every script it produced keeps running unchanged and remains maintainable by hand.
From that summit, the next mountain is visible: representing in typed intent the scripts that still defeat it, without claiming a guarantee the tool does not verify.

## Scope

`emitsh` is an authoring tool for typed shell intent, not a post-hoc linter for hand-written shell.
It is not an interactive shell and does not try to replace one.
It is not a target-machine runtime: a generated script needs only the shell it names.
It is not a general-purpose programming language compiler targeting shell; only typed intent about shell crosses into generated output.
Every script and library declares an explicit portability target with no silent default target, and the tool never leaks constructs outside that target.
The language core owns the shell language alone and does not absorb wrappers for third-party command-line tools or the higher-level tools built on top of it.
Independent libraries built on the foundation compose inside one generated script without colliding or coordinating out of band.
Compatibility between targets is strictly one-way: a library written for a stricter target composes only into scripts whose target includes it, never the reverse, and importing a library never widens a script's target.
It does not emulate external system utilities or assume that external utilities and third-party commands share availability, flags, or exit codes across machines.
The public project owns shared, general-purpose shell generation; private workflows and organization-specific harnesses stay outside it.
The repository is maintained under human responsibility: contributors may delegate work to coding agents, but a human stays responsible for every submitted change.

- A change aligns when it catches a class of structural shell mistakes before execution, models the semantics of a supported target more faithfully, or makes real script logic easier for agents and humans to write, test, and verify, and clearer for humans to read, without weakening safety, guessing silently, or adding fragile workarounds.
- A change aligns when it keeps every target's portability promise plainly stated and honest, makes explicit target declaration clean with no silent default target, or strengthens safe, collision-free, one-way composition of stricter-target libraries into targets that include them.
- A change aligns when it keeps emitted shell ordinary, readable, deterministic, author-controlled, and usable by unmigrated projects, supports explicit, visible opt-outs into raw target semantics, reuses existing developer tooling and workflows, or communicates limits, deliberate refusals, rationales, and scope boundaries with candor and humility.
- A change should be resisted when it lets a known shell surprise through by default or in silence, guesses at ambiguous semantics, introduces a silent default target, leaves a generated script's portability target or assumptions unstated, widens a target's portability promise without an explicit target change, or allows richer or incompatible constructs or libraries into a stricter script.
- A change should be resisted when it adds avoidable authoring ceremony, obscures typed source for human readers, requires inventing bespoke tooling without a clear safety gain, adds a target runtime, obscures emitted shell, blocks explicit author opt-outs into raw target semantics or inserts long workarounds without author choice, removes control over sourceable output, or compiles ordinary programming-language code into shell instead of typed shell intent.
- A change should be resisted when it couples independent libraries through global assumptions, pulls third-party tool wrappers into the language core, assumes an external utility shares the same availability, flags, or exit codes across machines beyond what the chosen target guarantees, overstates what the tool guarantees, weakens safety or a stated refusal for authoring ease or faster adoption, or hands repository maintenance to autonomous agents without human responsibility.
