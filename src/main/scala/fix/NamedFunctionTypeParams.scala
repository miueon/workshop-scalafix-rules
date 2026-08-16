package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import java.nio.file.FileSystems
import java.nio.file.Path
import java.nio.file.Paths
import scala.meta._
import scala.util.Try
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.lint.LintSeverity
import scalafix.v1.Configuration
import scalafix.v1.Rule
import scalafix.v1.SyntacticDocument
import scalafix.v1.SyntacticRule
import scalafix.v1.XtensionSeqPatch

final case class NamedFunctionTypeParamsConfig(
  severity: String,
  excludePaths: List[String],
  minArity: Int,
  includeContextFunctions: Boolean
)

object NamedFunctionTypeParamsConfig {
  val default: NamedFunctionTypeParamsConfig =
    NamedFunctionTypeParamsConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      minArity = 2,
      includeContextFunctions = true
    )

  implicit val surface: Surface[NamedFunctionTypeParamsConfig] =
    metaconfig.generic.deriveSurface[NamedFunctionTypeParamsConfig]

  implicit val decoder: ConfDecoder[NamedFunctionTypeParamsConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NamedFunctionTypeParams(config: NamedFunctionTypeParamsConfig)
extends SyntacticRule("NamedFunctionTypeParams") {

  def this() = this(NamedFunctionTypeParamsConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NamedFunctionTypeParams")(this.config)
      .andThen(NamedFunctionTypeParamsOps.validate)
      .map(newConfig => new NamedFunctionTypeParams(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = NamedFunctionTypeParamsOps.docPath(doc)
    if (NamedFunctionTypeParamsOps.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else {
      val lints = NamedFunctionTypeParamsOps.collect(doc.tree, config).map { lint =>
        Patch.lint(lint)
      }
      lints.asPatch
    }
  }
}

private[fix] object NamedFunctionTypeParamsOps {

  def validate(config: NamedFunctionTypeParamsConfig): Configured[NamedFunctionTypeParamsConfig] =
    severityFromString(config.severity).map(_ => config)

  private def severityFromString(raw: String): Configured[LintSeverity] =
    raw.trim.toLowerCase match {
      case "warning" => Configured.ok(LintSeverity.Warning)
      case "error"   => Configured.ok(LintSeverity.Error)
      case other     =>
        Configured.error(
          s"Unknown NamedFunctionTypeParams.severity: $other (expected: warning|error)"
        )
    }

  private def severityUnsafe(raw: String): LintSeverity =
    raw.trim.toLowerCase match {
      case "error" => LintSeverity.Error
      case _       => LintSeverity.Warning
    }

  def docPath(doc: SyntacticDocument): Option[Path] =
    doc.input match {
      case Input.File(path, _) =>
        Try(Paths.get(path.toString)).toOption
      case Input.VirtualFile(path, _) =>
        Try(Paths.get(path)).toOption
      case _ =>
        None
    }

  def isExcluded(pathOpt: Option[Path], patterns: List[String]): Boolean =
    // #COMPLETION_DRIVE: Assuming PathMatcher globs work with absolute paths (same as other custom rules).
    // #SUGGEST_VERIFY: If exclusions misbehave, normalize to repo-relative paths before matching.
    pathOpt.exists { path =>
      patterns.exists { raw =>
        matchesPattern(raw, path)
      }
    }

  private def matchesPattern(raw: String, path: Path): Boolean = {
    val asString = path.toString
    if (raw.startsWith("glob:")) matchesGlob(raw, path)
    else asString.contains(raw)
  }

  private def matchesGlob(glob: String, path: Path): Boolean =
    Try(FileSystems.getDefault.getPathMatcher(glob).matches(path)).getOrElse(false)

  def collect(tree: Tree, config: NamedFunctionTypeParamsConfig): List[Diagnostic] =
    tree.collect {
      case t: Type.Function =>
        lintFunctionType(
          kind = "function type",
          params = t.paramClause.values,
          pos = t.pos,
          config = config
        )
      case t: Type.ContextFunction if config.includeContextFunctions =>
        lintFunctionType(
          kind = "context function type",
          params = t.paramClause.values,
          pos = t.pos,
          config = config
        )
    }.flatten

  private def lintFunctionType(
    kind: String,
    params: List[Type],
    pos: Position,
    config: NamedFunctionTypeParamsConfig
  ): Option[Diagnostic] = {
    val shouldLint = params.lengthCompare(config.minArity) >= 0
    if (!shouldLint) None
    else if (params.forall(hasExplicitParamName)) None
    else {
      val severity = severityUnsafe(config.severity)
      Some(
        Diagnostic(
          id = "",
          message =
            s"Multi-parameter $kind should name its parameters for readability, e.g. `(a: A, b: B) => C`.",
          position = pos,
          severity = severity
        )
      )
    }
  }

  private def hasExplicitParamName(paramType: Type): Boolean =
    // #COMPLETION_DRIVE: Assuming ScalaMeta represents `(x: A)` in a function type as `Type.TypedParam(x, A)`.
    // #SUGGEST_VERIFY: If Scala 3 syntax changes, validate by parsing representative snippets and checking `.structure`.
    paramType match {
      case Type.TypedParam.After_4_7_8(name, _, _) =>
        name match {
          case Name.Anonymous() => false
          case _                => true
        }
      case _ =>
        false
    }
}
