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

final case class NoSingleUsePassthroughHelperConfig(
  severity: String,
  excludePaths: List[String]
)

object NoSingleUsePassthroughHelperConfig {
  val default: NoSingleUsePassthroughHelperConfig =
    NoSingleUsePassthroughHelperConfig(
      severity = "warning",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      )
    )

  implicit val surface: Surface[NoSingleUsePassthroughHelperConfig] =
    metaconfig.generic.deriveSurface[NoSingleUsePassthroughHelperConfig]

  implicit val decoder: ConfDecoder[NoSingleUsePassthroughHelperConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoSingleUsePassthroughHelper(config: NoSingleUsePassthroughHelperConfig)
extends SyntacticRule("NoSingleUsePassthroughHelper") {

  def this() = this(NoSingleUsePassthroughHelperConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoSingleUsePassthroughHelper")(this.config)
      .andThen(NoSingleUsePassthroughHelperOps.validate)
      .map(newConfig => new NoSingleUsePassthroughHelper(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoSingleUsePassthroughHelperOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoSingleUsePassthroughHelperOps {

  def validate(config: NoSingleUsePassthroughHelperConfig): Configured[NoSingleUsePassthroughHelperConfig] =
    RepoLintRuleSupport
      .severityFromString("NoSingleUsePassthroughHelper", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoSingleUsePassthroughHelperConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    val source   = sourceTree(tree)

    collectStats(source.stats).collect {
      case defn if isSingleUseHelper(defn, source) =>
        Diagnostic(
          id = "",
          message =
            s"Private helper `${defn.name.value}` is a single-use pass-through. Inline it at the call site or add real semantics.",
          position = defn.name.pos,
          severity = severity
        )
    }
  }

  @nowarn("cat=deprecation")
  private def collectStats(stats: List[Stat]): List[Defn.Def] =
    stats.flatMap {
      case pkg: Pkg =>
        collectStats(pkg.stats)
      case traitDef: Defn.Trait =>
        collectStats(traitDef.templ.body.stats)
      case classDef: Defn.Class =>
        collectStats(classDef.templ.body.stats)
      case objectDef: Defn.Object =>
        collectStats(objectDef.templ.body.stats)
      case enumDef: Defn.Enum =>
        collectStats(enumDef.templ.body.stats)
      case defn: Defn.Def =>
        defn :: Nil
      case _ =>
        Nil
    }

  private def isSingleUseHelper(defn: Defn.Def, source: Source): Boolean =
    RepoLintRuleSupport.isPrivate(defn.mods) &&
      RepoLintRuleSupport.forwardedCall(defn.body).exists { case (_, args) =>
        RepoLintRuleSupport.forwardsParamsDirectly(args, paramNames(defn))
      } &&
      useCount(defn, source) == 1

  @nowarn("cat=deprecation")
  private def useCount(defn: Defn.Def, source: Source): Int =
    source.collect {
      case Term.Apply(Term.Name(name), _) if name == defn.name.value     => name
      case Term.ApplyType(Term.Name(name), _) if name == defn.name.value => name
    }.size

  @nowarn("cat=deprecation")
  private def paramNames(defn: Defn.Def): List[String] =
    defn.paramClauses.toList.flatMap(_.values.toList).map(_.name.value)

  private def sourceTree(tree: Tree): Source =
    tree match {
      case source: Source => source
      case _              => Source(Nil)
    }
}
