package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import java.nio.file.FileSystems
import java.nio.file.Path
import java.nio.file.Paths
import scala.annotation.nowarn
import scala.meta._
import scala.util.Try
import scala.util.matching.Regex
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.lint.LintSeverity
import scalafix.v1.Configuration
import scalafix.v1.Rule
import scalafix.v1.SyntacticDocument
import scalafix.v1.SyntacticRule
import scalafix.v1.XtensionSeqPatch

final case class NoDigitSuffixConfig(
  severity: String,
  excludePaths: List[String],
  exemptExact: List[String],
  exemptRegex: List[String]
)

object NoDigitSuffixConfig {
  val default: NoDigitSuffixConfig =
    NoDigitSuffixConfig(
      severity = "warning",
      excludePaths = List("glob:**/src_managed/**"),
      exemptExact = Nil,
      exemptRegex = List(
        "^sha(1|224|256|384|512)$",
        "^md5$",
        "^utf(8|16|32)$",
        "^base64$",
        "^http(2|3)$"
      )
    )

  implicit val surface: Surface[NoDigitSuffixConfig] =
    metaconfig.generic.deriveSurface[NoDigitSuffixConfig]

  implicit val decoder: ConfDecoder[NoDigitSuffixConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoDigitSuffix(config: NoDigitSuffixConfig) extends SyntacticRule("NoDigitSuffix") {

  def this() = this(NoDigitSuffixConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoDigitSuffix")(this.config)
      .andThen(NoDigitSuffixOps.validate)
      .map(newConfig => new NoDigitSuffix(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = NoDigitSuffixOps.docPath(doc)
    if (NoDigitSuffixOps.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else {
      val lints = NoDigitSuffixOps.collect(doc.tree, config).map { lint =>
        Patch.lint(lint)
      }
      lints.asPatch
    }
  }
}

private object NoDigitSuffixOps {

  final private case class BoundName(value: String, pos: Position)

  @nowarn("cat=deprecation")
  private def defParams(d: Defn.Def): List[Term.Param] =
    d.paramss.flatten

  @nowarn("cat=deprecation")
  private def forEnums(t: Term.For): List[Enumerator] =
    t.enums

  @nowarn("cat=deprecation")
  private def forYieldEnums(t: Term.ForYield): List[Enumerator] =
    t.enums

  def validate(config: NoDigitSuffixConfig): Configured[NoDigitSuffixConfig] =
    severityFromString(config.severity).map(_ => config)

  private def severityFromString(raw: String): Configured[LintSeverity] =
    raw.trim.toLowerCase match {
      case "warning" => Configured.ok(LintSeverity.Warning)
      case "error"   => Configured.ok(LintSeverity.Error)
      case other     => Configured.error(s"Unknown NoDigitSuffix.severity: $other (expected: warning|error)")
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
    // #COMPLETION_DRIVE: Assuming PathMatcher globs work with absolute paths (same as LintMetrics).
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

  def collect(tree: Tree, config: NoDigitSuffixConfig): List[Diagnostic] = {
    val severity      = severityUnsafe(config.severity)
    val exemptExact   = config.exemptExact.toSet
    val exemptRegexes = compileRegexes(config.exemptRegex)

    val mk = (name: String, pos: Position, kind: String) =>
      Diagnostic(
        id = "",
        message =
          s"Name ends with digits: `$name` ($kind). Use a role-based name (e.g., `prev/next/updated`) instead; shadowing is disallowed in this repo.",
        position = pos,
        severity = severity
      )

    tree.collect {
      case d: Defn.Val =>
        d.pats.flatMap(pat => patNames(pat)).flatMap { name =>
          toDiagnostic(name, "val binding", exemptExact, exemptRegexes, mk)
        }
      case d: Defn.Var =>
        d.pats.flatMap(pat => patNames(pat)).flatMap { name =>
          toDiagnostic(name, "var binding", exemptExact, exemptRegexes, mk)
        }
      case d: Defn.Def =>
        defParams(d).flatMap { p =>
          paramName(p).flatMap { name =>
            toDiagnostic(name, "param", exemptExact, exemptRegexes, mk)
          }
        }
      case t: Term.For =>
        forEnums(t).flatMap(enumNames).flatMap { name =>
          toDiagnostic(name, "for binding", exemptExact, exemptRegexes, mk)
        }
      case t: Term.ForYield =>
        forYieldEnums(t).flatMap(enumNames).flatMap { name =>
          toDiagnostic(name, "for binding", exemptExact, exemptRegexes, mk)
        }
      case c: Case =>
        patNames(c.pat).flatMap { name =>
          toDiagnostic(name, "pattern binder", exemptExact, exemptRegexes, mk)
        }
    }.flatten
  }

  private def compileRegexes(raws: List[String]): List[Regex] =
    // #COMPLETION_DRIVE: Assuming ignoring invalid regex patterns is preferable to failing all scalafix runs.
    // #SUGGEST_VERIFY: If you prefer strict config, change to Configured error on invalid regex patterns.
    raws.flatMap(r => Try(new Regex(r)).toOption)

  private def toDiagnostic(
    name: BoundName,
    kind: String,
    exemptExact: Set[String],
    exemptRegexes: List[Regex],
    mk: (String, Position, String) => Diagnostic
  ): Option[Diagnostic] =
    if (isViolation(name.value, exemptExact, exemptRegexes)) Some(mk(name.value, name.pos, kind))
    else None

  private def isViolation(name: String, exemptExact: Set[String], exemptRegexes: List[Regex]): Boolean =
    hasDigitSuffix(name) &&
      !exemptExact.contains(name) &&
      !exemptRegexes.exists(_.pattern.matcher(name).matches())

  private def hasDigitSuffix(name: String): Boolean =
    name.nonEmpty &&
      name != "_" &&
      !name.startsWith("_") && // ignore `_1` / `_2` tuple accessors and similar
      name.lastOption.exists(_.isDigit)

  private def enumNames(e: Enumerator): List[BoundName] =
    e match {
      case Enumerator.Generator(pat, _) => patNames(pat)
      case Enumerator.Val(pat, _)       => patNames(pat)
      case _: Enumerator.Guard          => Nil
    }

  private def paramName(p: Term.Param): Option[BoundName] =
    p.name match {
      case Name.Anonymous() => None
      case other            => Some(BoundName(other.value, other.pos))
    }

  @nowarn("cat=deprecation")
  private def patNames(pat: Pat): List[BoundName] =
    pat match {
      case Pat.Var(name) =>
        List(BoundName(name.value, name.pos))
      case Pat.Typed(lhs, _) =>
        patNames(lhs)
      case Pat.Bind(lhs, rhs) =>
        patNames(lhs) ++ patNames(rhs)
      case Pat.Tuple(args) =>
        args.flatMap(patNames)
      case Pat.Extract(_, args) =>
        args.flatMap(patNames)
      case Pat.ExtractInfix(lhs, _, rhs) =>
        patNames(lhs) ++ rhs.flatMap(patNames)
      case Pat.Interpolate(_, _, args) =>
        args.flatMap(patNames)
      case Pat.Alternative(lhs, rhs) =>
        // #COMPLETION_DRIVE: Assuming it is still useful to lint binders in `a | b` patterns (even if they may be unreachable).
        // #SUGGEST_VERIFY: If this produces confusing diagnostics, skip `Pat.Alternative` entirely.
        patNames(lhs) ++ patNames(rhs)
      case _ =>
        Nil
    }
}
