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

final case class NoFullyQualifiedNamesConfig(
  severity: String,
  excludePaths: List[String],
  packageRoots: List[String],
  minSegments: Int
)

object NoFullyQualifiedNamesConfig {
  val default: NoFullyQualifiedNamesConfig =
    NoFullyQualifiedNamesConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      packageRoots = List(
        "_root_",
        "ai",
        "cats",
        "com",
        "deepresearch",
        "doobie",
        "fs2",
        "io",
        "java",
        "javax",
        "org",
        "realworld",
        "scala",
        "scalafix",
        "sttp"
      ),
      minSegments = 2
    )

  implicit val surface: Surface[NoFullyQualifiedNamesConfig] =
    metaconfig.generic.deriveSurface[NoFullyQualifiedNamesConfig]

  implicit val decoder: ConfDecoder[NoFullyQualifiedNamesConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoFullyQualifiedNames(config: NoFullyQualifiedNamesConfig)
extends SyntacticRule("NoFullyQualifiedNames") {

  def this() = this(NoFullyQualifiedNamesConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoFullyQualifiedNames")(this.config)
      .andThen(NoFullyQualifiedNamesOps.validate)
      .map(newConfig => new NoFullyQualifiedNames(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoFullyQualifiedNamesOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoFullyQualifiedNamesOps {

  final private case class Candidate(pos: Position, rendered: String)

  def validate(config: NoFullyQualifiedNamesConfig): Configured[NoFullyQualifiedNamesConfig] =
    RepoLintRuleSupport
      .severityFromString("NoFullyQualifiedNames", config.severity)
      .andThen { _ =>
        if (config.minSegments >= 2) Configured.ok(config)
        else Configured.error("NoFullyQualifiedNames.minSegments must be >= 2.")
      }

  def collect(tree: Tree, config: NoFullyQualifiedNamesConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    val roots    = config.packageRoots.toSet

    val importerRanges = importerQualifierRanges(tree)

    dedupeCandidates(termCandidates(tree, roots, config.minSegments) ::: typeCandidates(tree, roots, config.minSegments))
      .filterNot(candidate => isInsideImporter(candidate, importerRanges))
      .map { candidate =>
        Diagnostic(
          id = "",
          message =
            s"Do not use fully-qualified names in Scala code (`${candidate.rendered}`). Add an import instead.",
          position = candidate.pos,
          severity = severity
        )
      }
  }

  private def termCandidates(tree: Tree, roots: Set[String], minSegments: Int): List[Candidate] =
    tree.collect {
      case select: Term.Select =>
        selectChain(select).filter(isCandidate(_, roots, minSegments)).map(names =>
          Candidate(select.pos, names.mkString("."))
        )
    }.flatten

  private def typeCandidates(tree: Tree, roots: Set[String], minSegments: Int): List[Candidate] =
    tree.collect {
      case select: Type.Select =>
        typeChain(select).filter(isCandidate(_, roots, minSegments)).map(names =>
          Candidate(select.pos, names.mkString("."))
        )
    }.flatten

  // An import statement IS the remedy this rule asks for, so flagging the qualifier inside one is a
  // false positive: `import a.b.C.*` was reported as "Do not use fully-qualified names ... Add an
  // import instead", which is unactionable. Collect the qualifier span of every `Importer` and drop
  // any candidate that falls inside it. Deep names in importees stay unflagged; real code uses do not.
  private def importerQualifierRanges(tree: Tree): List[(Int, Int)] =
    tree.collect { case importer: Importer => (importer.ref.pos.start, importer.ref.pos.end) }

  private def isInsideImporter(candidate: Candidate, importerRanges: List[(Int, Int)]): Boolean =
    importerRanges.exists { case (start, end) =>
      candidate.pos.start >= start && candidate.pos.end <= end
    }

  private def dedupeCandidates(candidates: List[Candidate]): List[Candidate] =
    candidates.filterNot { candidate =>
      candidates.exists { other =>
        (other ne candidate) &&
        other.pos.start <= candidate.pos.start &&
        other.pos.end >= candidate.pos.end &&
        (other.pos.start < candidate.pos.start || other.pos.end > candidate.pos.end)
      }
    }

  private def isCandidate(names: List[String], roots: Set[String], minSegments: Int): Boolean =
    names.length >= minSegments &&
      roots.contains(names.head) &&
      names.tail.nonEmpty &&
      names.tail.exists(segment => segment.nonEmpty && Character.isUpperCase(segment.head))

  @nowarn("cat=deprecation")
  private def selectChain(term: Term): Option[List[String]] =
    term match {
      case Term.Name(name) =>
        Some(List(name))
      case Term.Select(qual, name) =>
        selectChain(qual).map(_ :+ name.value)
      case Term.ApplyType(fun, _) =>
        selectChain(fun)
      case _ =>
        None
    }

  private def typeChain(tpe: Type): Option[List[String]] =
    tpe match {
      case Type.Name(name) =>
        Some(List(name))
      case Type.Select(qual, name) =>
        refChain(qual).map(_ :+ name.value)
      case Type.Project(qual, name) =>
        typeChain(qual).map(_ :+ name.value)
      case _ =>
        None
    }

  private def refChain(ref: Term.Ref): Option[List[String]] =
    ref match {
      case Term.Name(name) =>
        Some(List(name))
      case Term.Select(qual: Term.Ref, name) =>
        refChain(qual).map(_ :+ name.value)
      case _ =>
        None
    }
}
