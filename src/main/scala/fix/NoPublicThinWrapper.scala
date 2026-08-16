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

final case class NoPublicThinWrapperConfig(
  severity: String,
  excludePaths: List[String]
)

object NoPublicThinWrapperConfig {
  val default: NoPublicThinWrapperConfig =
    NoPublicThinWrapperConfig(
      severity = "warning",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      )
    )

  implicit val surface: Surface[NoPublicThinWrapperConfig] =
    metaconfig.generic.deriveSurface[NoPublicThinWrapperConfig]

  implicit val decoder: ConfDecoder[NoPublicThinWrapperConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoPublicThinWrapper(config: NoPublicThinWrapperConfig)
extends SyntacticRule("NoPublicThinWrapper") {

  def this() = this(NoPublicThinWrapperConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoPublicThinWrapper")(this.config)
      .andThen(NoPublicThinWrapperOps.validate)
      .map(newConfig => new NoPublicThinWrapper(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoPublicThinWrapperOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoPublicThinWrapperOps {

  def validate(config: NoPublicThinWrapperConfig): Configured[NoPublicThinWrapperConfig] =
    RepoLintRuleSupport
      .severityFromString("NoPublicThinWrapper", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoPublicThinWrapperConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    collectStats(sourceStats(tree), severity)
  }

  private def collectStats(stats: List[Stat], severity: scalafix.lint.LintSeverity): List[Diagnostic] =
    stats.flatMap {
      case pkg: Pkg =>
        collectStats(pkg.stats, severity)
      case traitDef: Defn.Trait =>
        collectMemberDefs(traitDef.templ.body.stats, traitDef.templ.inits, severity)
      case classDef: Defn.Class =>
        collectMemberDefs(classDef.templ.body.stats, classDef.templ.inits, severity)
      case objectDef: Defn.Object =>
        collectMemberDefs(objectDef.templ.body.stats, objectDef.templ.inits, severity)
      case enumDef: Defn.Enum =>
        collectMemberDefs(enumDef.templ.body.stats, enumDef.templ.inits, severity)
      case _ =>
        Nil
    }

  private def collectMemberDefs(
    stats: List[Stat],
    parentInits: List[Init],
    severity: scalafix.lint.LintSeverity
  ): List[Diagnostic] =
    if (extendsJsObject(parentInits)) Nil
    else
      stats.collect {
        case defn: Defn.Def if RepoLintRuleSupport.isVisible(defn.mods) && isThinWrapper(defn) =>
          Diagnostic(
            id = "",
            message =
              s"Public method `${defn.name.value}` is a thin wrapper. Remove the pass-through or add real semantics at this boundary.",
            position = defn.name.pos,
            severity = severity
          )
      }

  private def extendsJsObject(inits: List[Init]): Boolean =
    inits.exists { init =>
      val typeStr = init.tpe.toString
      typeStr == "js.Object" || typeStr == "js.Any"
    }

  private def isThinWrapper(defn: Defn.Def): Boolean =
    RepoLintRuleSupport.forwardedCall(defn.body).exists { case (select, args) =>
      !select.qual.isInstanceOf[Term.This] &&
      RepoLintRuleSupport.forwardsParamsDirectly(args, paramNames(defn))
    }

  @nowarn("cat=deprecation")
  private def paramNames(defn: Defn.Def): List[String] =
    defn.paramClauses.toList.flatMap(_.values.toList).map(_.name.value)

  private def sourceStats(tree: Tree): List[Stat] =
    tree match {
      case source: Source => source.stats
      case _              => Nil
    }
}
