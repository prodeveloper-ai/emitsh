# Refusals and limits

What emitsh deliberately does not do, and where its static guarantees stop (`NFR-5`).
Each milestone adds the entries it makes true; `ARCHITECTURE.md`, section 9, lists the ones planned for version 1.

| Subject | Status | Reason |
| :--- | :--- | :--- |
| A script written inside another script or block | refused | An operation that the inner target refuses would reach the outer script in silence. Define each script outside. |
| `ls \| grep && pwd` without parentheses | refused | Scala binds `&&` tighter than `\|`, and the shell the other way round. Write `(ls \| grep) && pwd`. |
| The type of what a command prints | limit | In `typedCmd[A]`, `A` is the author's claim, and emitsh does not verify it. `Num` is refused, because Bash would run commands in the text. |
| `typedCmd[A]`, `arg[A]` or `envVar[A]` with the type parameter of a helper | refused | `A` could turn out to be `Num` or `Nothing` where the helper is used. Make the helper an `inline def`, and the type is checked at each use. |
| `typedLit` with an opaque type, inside the scope that defines it | limit | Inside that scope Scala sees `opaque type Tag <: Str = Str` as `Str`, which `typedLit` refuses. Call it from outside the scope. |
| `null` passed as a `Builder` | limit | Scala allows it, and it defeats the checks of the target and its capabilities. An operation that writes a statement fails on it when the script is built. |
| Variables that the shell sets for its own use, such as `RANDOM`, `PWD` and `_` | refused | The shell may replace the value that a script assigns, in at least one shell of the targets. |
| `arg[Num]`, `envVar[Num]` and `typedCmd[Num]` | refused | Bash evaluates a text that it calculates with: with `n[$(id)]` as the first argument, `$((n + $1))` runs `id`, also in `bash --posix`. Read the value as `Str`, and check it in the script with `parseNum(...) orElse exit(1)` or `orDefault 4`. |
| `arg[Silent]` and `envVar[Silent]` | refused | `Silent` is said of a command that prints nothing. |
| A number with leading zeros or a plus sign, in `parseNum` | refused | The shell reads `010` as 8, and `08` is an error. `parseNum` takes `0`, or digits that do not start with 0, with or without one `-` before them. |
| The size of a number | limit | `parseNum` checks the digits and not the size, and arithmetic of the shell has 64 bits. A result that is too large wraps around in every shell. For a text of 20 digits in a variable Bash and BusyBox calculate with another number, and dash stops with an error. |
| `parseNum` that fails because its capture failed | limit | The fallback runs, but `$?` is 0 there. To act on the exit status, give the capture to a variable with a fallback of its own first. |
| An `orElse` of `parseNum` that does not end with `exit` | refused | The script would go on with a text that is no number. `orDefault` goes on with another number. |
| `n := parseNum(x) orDefault n` | refused | While the fallback runs, `n` holds the text of `x` and not its old value. Check the text in a variable of its own, and assign that to `n`. After `n := 0` in the fallback, `n` can be read again. |
| Division by a number that is known only when the script runs | refused | Bash outside POSIX mode reports a division by zero, skips the command, and goes on with the old value and status 0, also under `set -e`. Check the number, and divide by `unsafeNonZero(n)`. A divisor that is written as 0 is refused as well. |
| `unsafeNonZero(n)` | limit | The author answers for it that `n` is not zero where the expression is used. If it is zero, plain Bash skips the command, and a variable that `define` makes there keeps what the environment put under its name. It does not help with the smallest number divided by -1, which ends dash and Bash 3.2 with a signal. |
| A capture inside a word, an argument or another capture | refused | The shell ignores a `$(...)` that fails there, also under `set -e`: `rm -rf "$(cat missing)/cache"` removes `/cache`. Give the capture to a variable first, or write `capture(...).unsafeInline`. |
| `capture(...).unsafeInline` | limit | The author accepts that the shell may ignore the exit status of the commands. |
| A capture of a pipe whose first command fails, on POSIX | limit | A pipe has the status of its last command. In `capture(cmd("cat", file) \| cmd("tr", "a", "b")) orElse exit(9)` the fallback does not run when `cat` fails. Capture the first command alone, with its fallback, and give the variable to the second: `printf("%s", text) \| cmd("tr", "a", "b")`. |
| A failed capture without `orElse`, with `errexit = false` | limit | The script goes on, with what the commands printed before they failed. `errexit` is what ends the script there. Give every capture an `orElse`. |
| The type of an argument or an environment variable | limit | In `arg[A]` and `envVar[A]`, `A` is the author's claim, and emitsh does not verify it. `Num` is refused. |
| `s"$v"` or `"--x=" + v` in place of `str"--x=$v"` | refused | Scala would write the name and the address of a Scala object. Building the script throws an exception. |
| A helper inside a script, called from a nested block | refused | Without a `Builder` of its own it would write outside the block that calls it. Building the script throws an exception; write `def fail()(using Builder[Posix2017, Capability])`. |
| A command or a capture that is never given to `run` or `define` | limit | It is only a value, and the script does not hold it. The compiler options `-Wnonunit-statement` and `-Wvalue-discard` together warn about it, on Scala 3.3 and 3.9; switch them on. |
| `lastStatus` as a value | refused | Every command overwrites `$?`, so a value that is used later would give the status of another command. Save it right after the command, with `defineLastStatus("status")` or `saveLastStatus(status)`. |
| A Scala `val` that holds an expression, after a variable in it changed | limit | An expression is evaluated where it is used, not where it is written: after `val next = i + 1; i := 10`, `next` is 11. `define` keeps the value of that moment. |
| `exit` with a negative number that is known only at run time | limit | dash and BusyBox stop with an error and status 2, and Bash wraps the number: -1 is 255. BusyBox also refuses `-0`, which `parseNum` accepts. |
| `exit(n)` with a number above 255 that is known only at run time | limit | The shell keeps the last 8 bits, so 256 and 512 are 0, which means success. Check the number before, or exit with a number that is written in the script. |
| `scriptPath` of a script started through a link to the file | limit | `$0` is the path of the link, so `dirname(scriptPath)` is the folder of the link. A link to a folder above the script is resolved by `cd(...) && pwd()`. |
| `scriptPath` of a script started as `bash name.sh` and found on PATH | limit | `$0` is `name.sh`, so `dirname(scriptPath)` is the directory of the caller. |
| `commandCheck` with a path | refused | `command -v /tmp` succeeds in dash and BusyBox, although a directory cannot run. Write `cmd("test", "-f", file) && cmd("test", "-x", file)`. A name that is a path only at run time is not noticed. |
| `commandCheck` and a file on PATH that is not executable | limit | BusyBox and Bash find it. dash and `bash --posix` do not. |
| A command whose name starts with `%` | refused | Bash takes it for a job, in quotes as well. Call it by a path, such as `./%name`. A name known only at run time fails in Bash. |
| Half of a surrogate pair in a text | refused | It is no character, and a file cannot hold it. Building the script throws an exception. |
| A `withEnv` value that reads a name set earlier on the same command | refused | In `HOME=/x CFG="$HOME/c" cmd`, dash, BusyBox and Bash 5.2 read the new HOME, and Bash 3.2 the old one. The same goes for any capture after an earlier name, whose commands would run with that name set. |
| `withEnv` with a special builtin whose name is known only at run time | limit | dash, BusyBox and `bash --posix` keep the variable for the rest of the script. For a name that is written in the script, `command` is put before it. |
| An expression of thousands of nested operations | refused | The compiler follows the nesting on its stack. Split it with `define`. |
| `run(a && b)` under `set -e` | limit | The shell does not stop when `a` fails, because `a` is a condition there. Write `run(a)` and `run(b)`. |
| Newlines at the end of a captured text | limit | `$(...)` drops them in every shell, so the path of a directory whose name ends with a newline is lost. |
| `cd` with a path known only at run time | limit | `cd -- "$dir"` goes to the previous directory when `dir` is `-`, and stays where it is when `dir` is empty. A literal `-` is written `./-`. |
| A NUL character in a text | refused | No shell can hold one, and Bash does not run a script that contains one. Building the script throws an exception. |
| Two variables of one name in a script | refused | The shell has one variable of that name, in nested blocks as well, so a text could take the place of a number. Assign with `:=`, or choose another name. |
| `envVar[A]("X")` after the script has defined its own `X` | refused | It would read the variable of the script. Use the variable that `define` gave back, or save the value of the environment under another name first. |
| A variable that is used after the block that defines it, or in another script | refused | The block may not have run, and the shell would then take the value from the environment. Define the variable before the block, and assign it inside with `:=`. |
| `cmd("read", "n")` or another command that sets a variable, such as `unset`, `export`, `getopts` or `printf -v` | limit | emitsh does not see that `n` changes, so a number can become any text, which Bash evaluates when it calculates with it. Read a line with `define("line", capture(cmd("head", "-n", "1")))`, and make it a number with `parseNum`. |
| `null`, unchecked casts, and matches such as `case x: Var[Num]` | limit | Scala erases the type of a variable when the program runs, so such a match takes a `Var[Str]` too. A type member with impossible bounds, as `type T >: Str <: Num` in an object that is `null`, does the same without a warning. Match on `Var[?]`, and pass the typed value along. |
| A failing test assertion that compares expressions | limit | Test frameworks print both sides, and an expression has no text, so the report shows the exception of its `toString`. Compare compiled scripts, with `HostAssert.assertSnapshot`. |
| `withEnv` with a name such as `UID` or `GROUPS` | refused | Bash fails on it, or does not pass the value to the command. |
| A stub for a builtin, in `ShRunner` | refused | The shell never looks for it on PATH, and the test would run the real command. |
