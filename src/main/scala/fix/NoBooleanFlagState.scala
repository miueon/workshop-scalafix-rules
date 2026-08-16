package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1.Configuration
import scalafix.v1.Rule
import scalafix.v1.SyntacticDocument
import scalafix.v1.SyntacticRule
import scalafix.v1.XtensionSeqPatch

final case class NoBooleanFlagStateConfig(
  severity: String,
  excludePaths: List[String]
)

object NoBooleanFlagStateConfig {
  val default: NoBooleanFlagStateConfig =
    NoBooleanFlagStateConfig(
      severity = "warning",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      )
    )

  implicit val surface: Surface[NoBooleanFlagStateConfig] =
    metaconfig.generic.deriveSurface[NoBooleanFlagStateConfig]

  implicit val decoder: ConfDecoder[NoBooleanFlagStateConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoBooleanFlagState(config: NoBooleanFlagStateConfig)
extends SyntacticRule("NoBooleanFlagState") {

  def this() = this(NoBooleanFlagStateConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoBooleanFlagState")(this.config)
      .andThen(NoBooleanFlagStateOps.validate)
      .map(newConfig => new NoBooleanFlagState(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoBooleanFlagStateOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoBooleanFlagStateOps {

  def validate(config: NoBooleanFlagStateConfig): Configured[NoBooleanFlagStateConfig] =
    RepoLintRuleSupport
      .severityFromString("NoBooleanFlagState", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoBooleanFlagStateConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)

    tree.collect {
      case defn: Defn.Var if isBooleanVar(defn) =>
        Diagnostic(
          id = "",
          message =
            s"Mutable boolean `${defn.pats.head.syntax}` is usually a state-machine smell. Prefer an ADT, Ref state, or a more explicit status model.",
          position = defn.pos,
          severity = severity
        )
      case decl: Decl.Var if isBooleanDecl(decl) =>
        Diagnostic(
          id = "",
          message =
            s"Mutable boolean `${decl.pats.head.syntax}` is usually a state-machine smell. Prefer an ADT, Ref state, or a more explicit status model.",
          position = decl.pos,
          severity = severity
        )
    }
  }

  private def isBooleanVar(defn: Defn.Var): Boolean =
    defn.decltpe.exists(isBooleanType) || defn.rhs.exists(_.isInstanceOf[Lit.Boolean])

  private def isBooleanDecl(decl: Decl.Var): Boolean =
    isBooleanType(decl.decltpe)

  private def isBooleanType(tpe: Type): Boolean =
    tpe.syntax == "Boolean" || tpe.syntax.endsWith(".Boolean")
}
