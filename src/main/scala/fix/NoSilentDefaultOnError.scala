package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import scala.annotation.nowarn
import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1.Configuration
import scalafix.v1.Rule
import scalafix.v1.SyntacticDocument
import scalafix.v1.SyntacticRule
import scalafix.v1.XtensionSeqPatch

final case class NoSilentDefaultOnErrorConfig(
  severity: String,
  excludePaths: List[String],
  errorBearingMethodNames: List[String],
  errorBearingObjectNames: List[String]
)

object NoSilentDefaultOnErrorConfig {
  val default: NoSilentDefaultOnErrorConfig =
    NoSilentDefaultOnErrorConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      errorBearingMethodNames = List("as", "decode", "either", "parse"),
      errorBearingObjectNames = List("Try")
    )

  implicit val surface: Surface[NoSilentDefaultOnErrorConfig] =
    metaconfig.generic.deriveSurface[NoSilentDefaultOnErrorConfig]

  implicit val decoder: ConfDecoder[NoSilentDefaultOnErrorConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoSilentDefaultOnError(config: NoSilentDefaultOnErrorConfig)
extends SyntacticRule("NoSilentDefaultOnError") {

  def this() = this(NoSilentDefaultOnErrorConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoSilentDefaultOnError")(this.config)
      .andThen(NoSilentDefaultOnErrorOps.validate)
      .map(newConfig => new NoSilentDefaultOnError(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoSilentDefaultOnErrorOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoSilentDefaultOnErrorOps {

  def validate(config: NoSilentDefaultOnErrorConfig): Configured[NoSilentDefaultOnErrorConfig] =
    RepoLintRuleSupport
      .severityFromString("NoSilentDefaultOnError", config.severity)
      .map(_ => config)

  @nowarn("cat=deprecation")
  def collect(tree: Tree, config: NoSilentDefaultOnErrorConfig): List[Diagnostic] = {
    val severity                = RepoLintRuleSupport.severityUnsafe(config.severity)
    val errorBearingMethods     = config.errorBearingMethodNames.toSet
    val errorBearingObjectNames = config.errorBearingObjectNames.toSet

    tree.collect {
      case apply @ Term.Apply(Term.Select(receiver, Term.Name("getOrElse")), _)
        if isDefaultingErrorReceiver(receiver, errorBearingMethods, errorBearingObjectNames) =>
        Diagnostic(
          id = "",
          message =
            "Do not default away parse or decode failures. Preserve the error or handle it explicitly at the boundary.",
          position = apply.pos,
          severity = severity
        )
      case apply @ Term.Apply(Term.Select(receiver, Term.Name("fold")), List(_, identityArg))
        if isDefaultingErrorReceiver(receiver, errorBearingMethods, errorBearingObjectNames) &&
          isIdentity(identityArg) =>
        Diagnostic(
          id = "",
          message =
            "Do not fold error-bearing values into silent defaults. Preserve the failure or map it into a typed boundary error.",
          position = apply.pos,
          severity = severity
        )
    }
  }

  private def isDefaultingErrorReceiver(
    receiver: Term,
    errorBearingMethods: Set[String],
    errorBearingObjectNames: Set[String]
  ): Boolean =
    receiver match {
      case Term.Select(inner, Term.Name("toOption")) =>
        NoErrorToOptionSwallowingOps.collect(inner,
          NoErrorToOptionSwallowingConfig.default.copy(
            errorBearingMethodNames = errorBearingMethods.toList,
            errorBearingObjectNames = errorBearingObjectNames.toList
          )).nonEmpty || isErrorBearingReceiver(inner, errorBearingMethods, errorBearingObjectNames)
      case other =>
        isErrorBearingReceiver(other, errorBearingMethods, errorBearingObjectNames)
    }

  @nowarn("cat=deprecation")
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

  @nowarn("cat=deprecation")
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

  private def isIdentity(term: Term): Boolean =
    term.syntax == "identity"
}
