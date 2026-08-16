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

final case class PreferEnumForSimpleAdtConfig(
  severity: String,
  excludePaths: List[String],
  minimumCases: Int
)

object PreferEnumForSimpleAdtConfig {
  val default: PreferEnumForSimpleAdtConfig =
    PreferEnumForSimpleAdtConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      minimumCases = 2
    )

  implicit val surface: Surface[PreferEnumForSimpleAdtConfig] =
    metaconfig.generic.deriveSurface[PreferEnumForSimpleAdtConfig]

  implicit val decoder: ConfDecoder[PreferEnumForSimpleAdtConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class PreferEnumForSimpleAdt(config: PreferEnumForSimpleAdtConfig)
extends SyntacticRule("PreferEnumForSimpleAdt") {

  def this() = this(PreferEnumForSimpleAdtConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("PreferEnumForSimpleAdt")(this.config)
      .andThen(PreferEnumForSimpleAdtOps.validate)
      .map(newConfig => new PreferEnumForSimpleAdt(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else PreferEnumForSimpleAdtOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object PreferEnumForSimpleAdtOps {

  def validate(config: PreferEnumForSimpleAdtConfig): Configured[PreferEnumForSimpleAdtConfig] =
    RepoLintRuleSupport
      .severityFromString("PreferEnumForSimpleAdt", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: PreferEnumForSimpleAdtConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    collectStats(sourceStats(tree), severity, config.minimumCases)
  }

  private def collectStats(
    stats: List[Stat],
    severity: scalafix.lint.LintSeverity,
    minimumCases: Int
  ): List[Diagnostic] =
    stats.flatMap {
      case pkg: Pkg =>
        collectStats(pkg.stats, severity, minimumCases)
      case traitDef: Defn.Trait
        if isSimpleParent(traitDef.templ) && caseObjectCount(stats, traitDef.name.value) >= minimumCases =>
        List(diagnostic(traitDef.name, severity))
      case classDef: Defn.Class
        if hasSealedMod(classDef.mods) && isSimpleParent(classDef.templ) &&
          caseObjectCount(stats, classDef.name.value) >= minimumCases =>
        List(diagnostic(classDef.name, severity))
      case _ =>
        Nil
    }

  private def diagnostic(name: Type.Name, severity: scalafix.lint.LintSeverity): Diagnostic =
    Diagnostic(
      id = "",
      message =
        s"Simple ADT `${name.value}` can be modeled as a Scala 3 `enum` instead of a sealed parent with case objects.",
      position = name.pos,
      severity = severity
    )

  private def isSimpleParent(templ: Template): Boolean =
    templ.stats.isEmpty

  private def caseObjectCount(stats: List[Stat], parentName: String): Int =
    stats.collect {
      case obj: Defn.Object
        if hasCaseMod(obj.mods) &&
          obj.templ.inits.exists(init => init.tpe.syntax == parentName || init.tpe.syntax.endsWith("." + parentName)) =>
        obj
    }.size

  private def hasCaseMod(mods: List[Mod]): Boolean =
    mods.exists(_.isInstanceOf[Mod.Case])

  private def hasSealedMod(mods: List[Mod]): Boolean =
    mods.exists(_.isInstanceOf[Mod.Sealed])

  private def sourceStats(tree: Tree): List[Stat] =
    tree match {
      case source: Source => source.stats
      case _              => Nil
    }
}
