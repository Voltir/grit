package grit.core.inbox

/** How a turn failed, as its journal and its ending write it ([[FailureKind.word]]). */
enum FailureKind extends caps.Pure {
  case Assembly, Model, Store, ToolsChanged, Uncleared, OutOfOutput, Undeclared, OverCap
}

object FailureKind {

  /** `kind` as written: `assembly`, `model`, `store`, `tools-changed`, `uncleared`,
    * `out-of-output`, `undeclared` or `over-cap`.
    */
  def word(kind: FailureKind): String = kind match {
    case Assembly => "assembly"
    case Model => "model"
    case Store => "store"
    case ToolsChanged => "tools-changed"
    case Uncleared => "uncleared"
    case OutOfOutput => "out-of-output"
    case Undeclared => "undeclared"
    case OverCap => "over-cap"
  }

  /** The kind [[word]] writes as `text`; `None` for any other. */
  def read(text: String): Option[FailureKind] = values.find(word(_) == text)
}
