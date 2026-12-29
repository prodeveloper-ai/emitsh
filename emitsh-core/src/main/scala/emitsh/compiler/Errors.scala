package emitsh.compiler

/** A list with at least one element. */
final case class Nel[+A](head: A, tail: List[A]):
  def toList: List[A] = head :: tail

/** What the compiler refuses. The id is stable; a program may rely on it. */
enum ErrorCode(val id: String):
  case DuplicateFnName extends ErrorCode("ES001")
  case HeredocCollision extends ErrorCode("ES002")
  case UnreachableStmt extends ErrorCode("ES003")
  case InvalidControlFlow extends ErrorCode("ES004")
  case RecursivePosixLocals extends ErrorCode("ES005")
  case HygieneCollision extends ErrorCode("ES006")
  case CrossScopeVarLeak extends ErrorCode("ES007")
  case InvalidExitCode extends ErrorCode("ES008")
  case TrapConflict extends ErrorCode("ES009")
  case TargetBoundaryViolation extends ErrorCode("ES010")
  case SplitLocalViolation extends ErrorCode("ES011")
  case TempDirWithoutCleanup extends ErrorCode("ES012")
  case UnusedPureVar extends ErrorCode("ES013")
  case DuplicateLocalVar extends ErrorCode("ES014")
  case RepeatedPosixTempDir extends ErrorCode("ES015")
  case SubshellTempDir extends ErrorCode("ES016")
  case ReadInPipeline extends ErrorCode("ES017")
  case InvalidRedirectFd extends ErrorCode("ES018")
  case DivisionByZero extends ErrorCode("ES019")
  case NonTerminatingFallback extends ErrorCode("ES020")
  case ExportedNumParam extends ErrorCode("ES021")
  case UncheckedNumRead extends ErrorCode("ES022")
  case HiddenPipeFailure extends ErrorCode("ES023")

/** The checks that an author can switch off. */
enum AuditRule(val code: ErrorCode):
  case TempDirWithoutCleanup extends AuditRule(ErrorCode.TempDirWithoutCleanup)

/** One thing that is wrong with a script. */
final case class ScriptError(
    code: ErrorCode,
    message: String,
    /** Where it is, such as `script:main`. */
    context: String,
    /** What to do about it. */
    hint: String,
)
