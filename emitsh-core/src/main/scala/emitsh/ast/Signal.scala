package emitsh.ast

/** What a trap waits for. `number` is the one that every system gives the signal: a shell that a signal ends has the status
  * 128 plus this number.
  */
enum Signal private[emitsh] (val number: Int):
  /** The end of the script, for whatever reason, and no signal. */
  case EXIT extends Signal(0)

  /** The terminal is gone. */
  case HUP extends Signal(1)

  /** Ctrl-C. */
  case INT extends Signal(2)

  /** Ctrl-\. */
  case QUIT extends Signal(3)

  /** What `kill` sends, and what a supervisor sends to stop a service. */
  case TERM extends Signal(15)
