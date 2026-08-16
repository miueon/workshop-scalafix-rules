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

final case class NoServiceAlgebraSummonerConfig(
  severity: String,
  excludePaths: List[String],
  capabilityAllowlist: List[String]
)

object NoServiceAlgebraSummonerConfig {
  val default: NoServiceAlgebraSummonerConfig =
    NoServiceAlgebraSummonerConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      capabilityAllowlist = List("Clock", "GenUUID", "Logger", "Random", "Time", "UUIDGen")
    )

  implicit val surface: Surface[NoServiceAlgebraSummonerConfig] =
    metaconfig.generic.deriveSurface[NoServiceAlgebraSummonerConfig]

  implicit val decoder: ConfDecoder[NoServiceAlgebraSummonerConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoServiceAlgebraSummoner(config: NoServiceAlgebraSummonerConfig)
extends SyntacticRule("NoServiceAlgebraSummoner") {

  def this() = this(NoServiceAlgebraSummonerConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoServiceAlgebraSummoner")(this.config)
      .andThen(NoServiceAlgebraSummonerOps.validate)
      .map(newConfig => new NoServiceAlgebraSummoner(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoServiceAlgebraSummonerOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoServiceAlgebraSummonerOps {

  def validate(config: NoServiceAlgebraSummonerConfig): Configured[NoServiceAlgebraSummonerConfig] =
    RepoLintRuleSupport
      .severityFromString("NoServiceAlgebraSummoner", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoServiceAlgebraSummonerConfig): List[Diagnostic] = {
    val severity  = RepoLintRuleSupport.severityUnsafe(config.severity)
    val allowlist = config.capabilityAllowlist.toSet

    tree.collect {
      case objectDef: Defn.Object
        if !allowlist.contains(objectDef.name.value) && hasServiceSummonerApply(objectDef) =>
        Diagnostic(
          id = "",
          message =
            s"Service algebra `${objectDef.name.value}` must not expose a summoner-style `apply`. Compose concrete interpreters manually at the wiring layer.",
          position = objectDef.name.pos,
          severity = severity
        )
    }
  }

  private def hasServiceSummonerApply(objectDef: Defn.Object): Boolean =
    objectDef.templ.body.stats.exists {
      case defn: Defn.Def if defn.name.value == "apply" =>
        returnsOwnType(defn, objectDef.name.value) &&
        hasOwnContextBound(defn, objectDef.name.value) &&
        isSummonBody(defn.body)
      case _ =>
        false
    }

  @nowarn("cat=deprecation")
  private def returnsOwnType(defn: Defn.Def, objectName: String): Boolean =
    defn.decltpe.exists {
      case Type.Apply(Type.Name(name), _) if name == objectName                 => true
      case Type.Apply(Type.Select(_, Type.Name(name)), _) if name == objectName => true
      case _                                                                    => false
    }

  @nowarn("cat=deprecation")
  private def hasOwnContextBound(defn: Defn.Def, objectName: String): Boolean =
    defn.tparams.exists { tparam =>
      tparam.tbounds.context.exists {
        case Type.Name(name)                 => name == objectName
        case Type.Select(_, Type.Name(name)) => name == objectName
        case _                               => false
      }
    }

  @nowarn("cat=deprecation")
  private def isSummonBody(term: Term): Boolean =
    RepoLintRuleSupport.stripSingleExprBlock(term) match {
      case Term.Name("summon") =>
        true
      case Term.ApplyType(Term.Name("summon"), _) =>
        true
      case _ =>
        false
    }
}
