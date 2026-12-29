package emitsh

// `import emitsh.*` is all a script needs (NFR-3). Each name is listed, because Scala does not export a
// whole package. What only authors of libraries need stays in emitsh.ext.
export emitsh.target.{ShellTarget, Posix2017, Bash32, Capability, Mktemp, CapSpec, Caps, Target, TargetId, script}
export emitsh.types.{Str, Num, NonZero, Path, Silent}
export emitsh.types.{Expr, Capture, WithFallback, NumCheck, CheckedNum, ParamRef, PositionalParam, Var, EnvVar, ArrayVar}
export emitsh.types.{Spread, allArgs, Arg, WordArg, NumArg, unsafeNonZero}
export emitsh.types.{AndOr, Pipeline, SingleCmd, SilencedCmd, MergedCmd, Command, RedirectSpec, &&, ||}
export emitsh.dsl.Builder
export emitsh.dsl.{path, str, scriptPath, argCount, lastStatus, shellPid, arg, envVar, capture, parseNum, +, -, `*`, /, %}
export emitsh.dsl.{run, define, defineLastStatus, saveLastStatus, exit}
export emitsh.dsl.{cmd, cd, pwd, dirname, basename, printf, echo, trueCmd, falseCmd, commandCheck}
export emitsh.ast.{CompilationUnit, Script}
export emitsh.compiler.{EmitSh, CompileConfig, ProtectiveOptions, ErrorCode, AuditRule, ScriptError, Nel}
