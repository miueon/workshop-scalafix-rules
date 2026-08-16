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

final case class NoErrorToOptionSwallowingConfig(
  severity: String,
  excludePaths: List[String],
  errorBearingMethodNames: List[String],
  errorBearingObjectNames: List[String]
)

object NoErrorToOptionSwallowingConfig {
  val default: NoErrorToOptionSwallowingConfig =
    NoErrorToOptionSwallowingConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      errorBearingMethodNames = List("as", "decode", "either", "get", "parse"),
      errorBearingObjectNames = List("Try")
    )

  implicit val surface: Surface[NoErrorToOptionSwallowingConfig] =
    metaconfig.generic.deriveSurface[NoErrorToOptionSwallowingConfig]

  implicit val decoder: ConfDecoder[NoErrorToOptionSwallowingConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoErrorToOptionSwallowing(config: NoErrorToOptionSwallowingConfig)
extends SyntacticRule("NoErrorToOptionSwallowing") {

  def this() = this(NoErrorToOptionSwallowingConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoErrorToOptionSwallowing")(this.config)
      .andThen(NoErrorToOptionSwallowingOps.validate)
      .map(newConfig => new NoErrorToOptionSwallowing(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoErrorToOptionSwallowingOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoErrorToOptionSwallowingOps {

  def validate(config: NoErrorToOptionSwallowingConfig): Configured[NoErrorToOptionSwallowingConfig] =
    RepoLintRuleSupport
      .severityFromString("NoErrorToOptionSwallowing", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoErrorToOptionSwallowingConfig): List[Diagnostic] = {
    val severity                = RepoLintRuleSupport.severityUnsafe(config.severity)
    val errorBearingMethods     = config.errorBearingMethodNames.toSet
    val errorBearingObjectNames = config.errorBearingObjectNames.toSet

    tree.collect {
      case selected @ Term.Select(receiver, Term.Name("toOption"))
        if isErrorBearingReceiver(receiver, errorBearingMethods, errorBearingObjectNames) =>
        Diagnostic(
          id = "",
          message =
            "Do not convert error-bearing values to Option. Preserve the error with Either/Validated or handle it explicitly at the boundary.",
          position = selected.name.pos,
          severity = severity
        )
    }
  }

  private def isErrorBearingReceiver(
    receiver: Term,
    errorBearingMethods: Set[String],
    errorBearingObjectNames: Set[String]
  ): Boolean =
    receiver match {
      case Term.Apply(fun, _) =>
        isErrorBearingApply(fun, errorBearingMethods, errorBearingObjectNames)
      case Term.ApplyType(fun, _) =>
        isErrorBearingApply(fun, errorBearingMethods, errorBearingObjectNames)
      case Term.Select(inner, _) =>
        isErrorBearingReceiver(inner, errorBearingMethods, errorBearingObjectNames)
      case _ =>
        false
    }

  private def isErrorBearingApply(
    fun: Term,
    errorBearingMethods: Set[String],
    errorBearingObjectNames: Set[String]
  ): Boolean =
    fun match {
      case Term.Name(name) =>
        errorBearingObjectNames.contains(name)
      case Term.Select(_, Term.Name(name)) =>
        errorBearingMethods.contains(name) || errorBearingObjectNames.contains(name)
      case Term.ApplyType(inner, _) =>
        isErrorBearingApply(inner, errorBearingMethods, errorBearingObjectNames)
      case _ =>
        false
    }
}
