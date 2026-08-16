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

final case class NoServiceTraitContextBoundsConfig(
  severity: String,
  excludePaths: List[String]
)

object NoServiceTraitContextBoundsConfig {
  val default: NoServiceTraitContextBoundsConfig =
    NoServiceTraitContextBoundsConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**")
    )

  implicit val surface: Surface[NoServiceTraitContextBoundsConfig] =
    metaconfig.generic.deriveSurface[NoServiceTraitContextBoundsConfig]

  implicit val decoder: ConfDecoder[NoServiceTraitContextBoundsConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoServiceTraitContextBounds(config: NoServiceTraitContextBoundsConfig)
extends SyntacticRule("NoServiceTraitContextBounds") {

  def this() = this(NoServiceTraitContextBoundsConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoServiceTraitContextBounds")(this.config)
      .andThen(NoServiceTraitContextBoundsOps.validate)
      .map(newConfig => new NoServiceTraitContextBounds(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoServiceTraitContextBoundsOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoServiceTraitContextBoundsOps {

  def validate(config: NoServiceTraitContextBoundsConfig): Configured[NoServiceTraitContextBoundsConfig] =
    RepoLintRuleSupport
      .severityFromString("NoServiceTraitContextBounds", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoServiceTraitContextBoundsConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    tree.collect {
      case traitDef: Defn.Trait if hasHigherKindedContextBound(traitDef) =>
        Diagnostic(
          id = "",
          message =
            "Service algebras must not put typeclass constraints on the trait. Move constraints to make/from constructors.",
          position = traitDef.name.pos,
          severity = severity
        )
    }
  }

  private def hasHigherKindedContextBound(traitDef: Defn.Trait): Boolean =
    traitDef.tparamClause.values.exists { typeParam =>
      hasTypeParameterClause(typeParam) && hasContextBound(typeParam)
    }

  private def hasTypeParameterClause(typeParam: Type.Param): Boolean =
    typeParam.tparamClause.values.nonEmpty

  private def hasContextBound(typeParam: Type.Param): Boolean =
    typeParam.tbounds.context.nonEmpty
}
