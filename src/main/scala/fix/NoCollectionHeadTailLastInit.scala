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

final case class NoCollectionHeadTailLastInitConfig(
  severity: String,
  excludePaths: List[String],
  methodNames: List[String],
  collectionConstructors: List[String],
  collectionReceiverSuffixes: List[String],
  safeReceiverSuffixes: List[String]
)

object NoCollectionHeadTailLastInitConfig {
  val default: NoCollectionHeadTailLastInitConfig =
    NoCollectionHeadTailLastInitConfig(
      severity = "warning",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      ),
      methodNames = List("head", "tail", "last", "init"),
      collectionConstructors = List("Array", "Chain", "Chunk", "List", "Map", "Seq", "Set", "Vector"),
      collectionReceiverSuffixes = List("Array", "Buffer", "Chain", "Chunk", "List", "Map", "Queue", "Seq", "Set",
        "Vector", "s"),
      safeReceiverSuffixes = List("Nel")
    )

  implicit val surface: Surface[NoCollectionHeadTailLastInitConfig] =
    metaconfig.generic.deriveSurface[NoCollectionHeadTailLastInitConfig]

  implicit val decoder: ConfDecoder[NoCollectionHeadTailLastInitConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoCollectionHeadTailLastInit(config: NoCollectionHeadTailLastInitConfig)
extends SyntacticRule("NoCollectionHeadTailLastInit") {

  def this() = this(NoCollectionHeadTailLastInitConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoCollectionHeadTailLastInit")(this.config)
      .andThen(NoCollectionHeadTailLastInitOps.validate)
      .map(newConfig => new NoCollectionHeadTailLastInit(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoCollectionHeadTailLastInitOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoCollectionHeadTailLastInitOps {

  def validate(config: NoCollectionHeadTailLastInitConfig): Configured[NoCollectionHeadTailLastInitConfig] =
    RepoLintRuleSupport
      .severityFromString("NoCollectionHeadTailLastInit", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoCollectionHeadTailLastInitConfig): List[Diagnostic] = {
    val severity    = RepoLintRuleSupport.severityUnsafe(config.severity)
    val methodNames = config.methodNames.toSet

    tree.collect {
      case select @ Term.Select(receiver, Term.Name(methodName))
        if methodNames.contains(methodName) && isLikelyPartialCollectionReceiver(receiver, config) =>
        Diagnostic(
          id = "",
          message =
            s"Do not call `.$methodName` on likely collection values in production code. Prefer total collection operators or typed non-empty inputs.",
          position = select.name.pos,
          severity = severity
        )
    }
  }

  @nowarn("cat=deprecation")
  private def isLikelyPartialCollectionReceiver(receiver: Term, config: NoCollectionHeadTailLastInitConfig): Boolean =
    receiver match {
      case Term.Name(name) =>
        config.collectionReceiverSuffixes.exists(name.endsWith) &&
        !config.safeReceiverSuffixes.exists(name.endsWith)
      case Term.Apply(Term.Name(name), _) =>
        config.collectionConstructors.contains(name)
      case Term.Select(inner, Term.Name(name))
        if name.startsWith("to") && config.collectionConstructors.contains(name.stripPrefix("to")) =>
        true
      case Term.Select(inner, Term.Name("values")) =>
        isLikelyPartialCollectionReceiver(inner, config)
      case _ =>
        false
    }
}
