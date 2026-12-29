package emitsh

// `import emitsh.*` is all a script needs (NFR-3). Each name is listed, because Scala does not export a
// whole package. What only authors of libraries need stays in emitsh.ext.
export emitsh.target.{ShellTarget, Posix2017, Bash32, Capability, Mktemp, CapSpec, Caps, Target, TargetId, script}
export emitsh.types.{Str, Num, Path, Silent}
export emitsh.types.{Expr, Capture, WithFallback, ParamRef, PositionalParam, Var, EnvVar, ArrayVar}
export emitsh.types.{Spread, allArgs, Arg, WordArg, NumArg}
export emitsh.types.{AndOr, Pipeline, SingleCmd, SilencedCmd, MergedCmd, Command, RedirectSpec, &&, ||}
export emitsh.dsl.Builder
export emitsh.ast.{CompilationUnit, Script}
