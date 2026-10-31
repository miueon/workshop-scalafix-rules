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

final case class LintMetricsMethodLinesOverride(
  pattern: String,
  maxMethodLines: Int
)

object LintMetricsMethodLinesOverride {
  val default: LintMetricsMethodLinesOverride =
    LintMetricsMethodLinesOverride(
      pattern = "",
      maxMethodLines = 0
    )

  implicit val surface: Surface[LintMetricsMethodLinesOverride] =
    metaconfig.generic.deriveSurface[LintMetricsMethodLinesOverride]

  implicit val decoder: ConfDecoder[LintMetricsMethodLinesOverride] =
    metaconfig.generic.deriveDecoder(default)
}

final case class LintMetricsFileLinesOverride(
  pattern: String,
  maxFileLines: Int,
  reason: String
)

object LintMetricsFileLinesOverride {
  val default: LintMetricsFileLinesOverride                   = LintMetricsFileLinesOverride("", 0, "")
  implicit val surface: Surface[LintMetricsFileLinesOverride] =
    metaconfig.generic.deriveSurface[LintMetricsFileLinesOverride]
  implicit val decoder: ConfDecoder[LintMetricsFileLinesOverride] =
    metaconfig.generic.deriveDecoder(default)
}

final case class LintMetricsConfig(
  maxNestingDepth: Int,
  maxMethodLines: Int,
  maxMethodLinesOverrides: List[LintMetricsMethodLinesOverride],
  maxFileLines: Int,
  maxFileLinesOverrides: List[LintMetricsFileLinesOverride],
  exemptObjectMethodNames: List[String],
  excludePaths: List[String]
)

object LintMetricsConfig {
  val default: LintMetricsConfig =
    LintMetricsConfig(
      maxNestingDepth = 6,
      maxMethodLines = 300,
      maxMethodLinesOverrides = Nil,
      maxFileLines = 1500,
      maxFileLinesOverrides = Nil,
      exemptObjectMethodNames = List("make", "from", "local", "dummy", "test"),
      excludePaths = Nil
    )

  implicit val surface: Surface[LintMetricsConfig] =
    metaconfig.generic.deriveSurface[LintMetricsConfig]

  implicit val decoder: ConfDecoder[LintMetricsConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class LintMetrics(config: LintMetricsConfig) extends SyntacticRule("LintMetrics") {

  def this() = this(LintMetricsConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf.getOrElse("LintMetrics")(this.config).andThen(LintMetricsOps.validate).map(newConfig =>
      new LintMetrics(newConfig)
    )

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = LintMetricsOps.docPath(doc)
    if (LintMetricsOps.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else {
      val lines          = LintMetricsOps.lines(doc.input.text)
      val maxMethodLines =
        LintMetricsOps.maxMethodLinesForFile(
          pathOpt = pathOpt,
          defaultMax = config.maxMethodLines,
          overrides = config.maxMethodLinesOverrides
        )
      val fileLint = LintMetricsOps.fileLengthLint(
        maxFileLines = LintMetricsOps.maxFileLinesForFile(pathOpt, config.maxFileLines, config.maxFileLinesOverrides),
        fileLineCount = lines.length,
        pos = doc.tree.pos
      )
      val defsLint = LintMetricsOps.methodLints(
        maxMethodLines = maxMethodLines,
        maxNestingDepth = config.maxNestingDepth,
        exemptObjectMethodNames = config.exemptObjectMethodNames,
        lines = lines,
        tree = doc.tree
      )
      Seq(fileLint, defsLint).asPatch
    }
  }
}

private[fix] object LintMetricsOps {

  def validate(config: LintMetricsConfig): Configured[LintMetricsConfig] =
    config.maxFileLinesOverrides.find(entry =>
      entry.pattern.trim.isEmpty || entry.reason.trim.isEmpty || entry.maxFileLines <= 0
    ) match {
      case Some(_) => Configured.error(
          "LintMetrics.maxFileLinesOverrides requires a pattern, a positive limit, and a non-empty reason"
        )
      case None => Configured.ok(config)
    }

  def maxFileLinesForFile(
    pathOpt: Option[Path],
    defaultMax: Int,
    overrides: List[LintMetricsFileLinesOverride]
  ): Int =
    pathOpt.fold(defaultMax) { path =>
      overrides.collectFirst { case entry if matchesPattern(entry.pattern, path) => entry.maxFileLines }.getOrElse(
        defaultMax
      )
    }

  def lines(text: String): Vector[String] =
    // #COMPLETION_DRIVE: Assuming splitting with `-1` is the most predictable "physical line" definition.
    // #SUGGEST_VERIFY: If off-by-one is annoying (final newline), switch to `linesIterator` and document it.
    text.split("\n", -1).toVector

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
    // #COMPLETION_DRIVE: Assuming PathMatcher globs (e.g. `glob:**/src_managed/**`) work with absolute paths.
    // #SUGGEST_VERIFY: If matching is flaky, normalize to repo-relative paths before matching.
    pathOpt.exists { path =>
      patterns.exists { raw =>
        matchesPattern(raw, path)
      }
    }

  def maxMethodLinesForFile(
    pathOpt: Option[Path],
    defaultMax: Int,
    overrides: List[LintMetricsMethodLinesOverride]
  ): Int =
    pathOpt.fold(defaultMax) { path =>
      // #COMPLETION_DRIVE: Assuming "first match wins" is the most predictable config precedence.
      // #SUGGEST_VERIFY: If you need more nuance, add `priority` and sort deterministically.
      overrides
        .collectFirst { case o if matchesPattern(o.pattern, path) => o.maxMethodLines }
        .getOrElse(defaultMax)
    }

  private def matchesPattern(raw: String, path: Path): Boolean = {
    val asString = path.toString
    if (raw.startsWith("glob:")) matchesGlob(raw, path)
    else asString.contains(raw)
  }

  private def matchesGlob(glob: String, path: Path): Boolean =
    Try(FileSystems.getDefault.getPathMatcher(glob).matches(path)).getOrElse(false)

  def fileLengthLint(maxFileLines: Int, fileLineCount: Int, pos: Position): Patch =
    if (maxFileLines > 0 && fileLineCount > maxFileLines)
      Patch.lint(
        Diagnostic(
          id = "",
          message = s"file length $fileLineCount exceeds max $maxFileLines",
          position = pos,
          severity = LintSeverity.Warning
        )
      )
    else Patch.empty

  def methodLints(
    maxMethodLines: Int,
    maxNestingDepth: Int,
    exemptObjectMethodNames: List[String],
    lines: Vector[String],
    tree: Tree
  ): Patch =
    methodPatches(
      tree = tree,
      inObjectOwner = false,
      maxMethodLines = maxMethodLines,
      maxNestingDepth = maxNestingDepth,
      exemptObjectMethodNames = exemptObjectMethodNames,
      lines = lines
    )

  private[fix] def exemptObjectMethods(tree: Tree, exemptObjectMethodNames: List[String]): List[Defn.Def] =
    collectObjectMethods(tree).filter(d => exemptObjectMethodNames.contains(d.name.value))

  private def collectObjectMethods(tree: Tree): List[Defn.Def] =
    tree match {
      case obj: Defn.Object =>
        obj.templ.body.stats.toList.flatMap(stat => collectDefsInObjectStats(stat))
      case other =>
        other.children.toList.flatMap(collectObjectMethods)
    }

  private def collectDefsInObjectStats(tree: Tree): List[Defn.Def] =
    tree match {
      case d: Defn.Def    => List(d)
      case _: Defn.Class  => Nil
      case _: Defn.Trait  => Nil
      case _: Defn.Enum   => Nil
      case _: Defn.Object => Nil
      case other          => other.children.toList.flatMap(collectDefsInObjectStats)
    }

  private def methodPatches(
    tree: Tree,
    inObjectOwner: Boolean,
    maxMethodLines: Int,
    maxNestingDepth: Int,
    exemptObjectMethodNames: List[String],
    lines: Vector[String]
  ): Patch =
    tree match {
      case obj: Defn.Object =>
        obj.templ.body.stats.toList
          .map { stat =>
            methodPatches(
              tree = stat,
              inObjectOwner = true,
              maxMethodLines = maxMethodLines,
              maxNestingDepth = maxNestingDepth,
              exemptObjectMethodNames = exemptObjectMethodNames,
              lines = lines
            )
          }
          .asPatch
      case _: Defn.Class | _: Defn.Trait | _: Defn.Enum =>
        tree.children.toList
          .map { child =>
            methodPatches(
              tree = child,
              inObjectOwner = false,
              maxMethodLines = maxMethodLines,
              maxNestingDepth = maxNestingDepth,
              exemptObjectMethodNames = exemptObjectMethodNames,
              lines = lines
            )
          }
          .asPatch
      case d: Defn.Def =>
        if (inObjectOwner && exemptObjectMethodNames.contains(d.name.value)) Patch.empty
        else
          Seq(
            methodLinesLint(maxMethodLines, lines, d),
            methodNestingLint(maxNestingDepth, d)
          ).asPatch
      case other =>
        other.children.toList
          .map { child =>
            methodPatches(
              tree = child,
              inObjectOwner = inObjectOwner,
              maxMethodLines = maxMethodLines,
              maxNestingDepth = maxNestingDepth,
              exemptObjectMethodNames = exemptObjectMethodNames,
              lines = lines
            )
          }
          .asPatch
    }

  private def methodLinesLint(maxMethodLines: Int, lines: Vector[String], d: Defn.Def): Patch =
    if (maxMethodLines <= 0) Patch.empty
    else {
      val pos = d.pos
      if (pos == Position.None) Patch.empty
      else {
        // #COMPLETION_DRIVE: Assuming `Position.startLine/endLine` are 0-based and inclusive range is desired.
        // #SUGGEST_VERIFY: If method length feels off, count from `d.body.pos` instead of `d.pos`.
        val start0 = pos.startLine
        val end0   = pos.endLine
        val count  = countNonBlankLines(lines, start0, end0)
        if (count > maxMethodLines)
          Patch.lint(
            Diagnostic(
              id = "",
              message = s"method lines $count exceeds max $maxMethodLines",
              position = d.name.pos,
              severity = LintSeverity.Warning
            )
          )
        else Patch.empty
      }
    }

  private def countNonBlankLines(lines: Vector[String], start0: Int, end0: Int): Int = {
    val last = lines.length - 1
    if (last < 0) 0
    else {
      val start = start0.max(0).min(last)
      val end   = end0.max(0).min(last)
      if (start > end) 0
      else lines.slice(start, end + 1).count(_.trim.nonEmpty)
    }
  }

  private def methodNestingLint(maxNestingDepth: Int, d: Defn.Def): Patch =
    if (maxNestingDepth <= 0) Patch.empty
    else {
      val depth = nestingDepth(d.body)
      if (depth > maxNestingDepth)
        Patch.lint(
          Diagnostic(
            id = "",
            message = s"nesting depth $depth exceeds max $maxNestingDepth",
            position = d.name.pos,
            severity = LintSeverity.Warning
          )
        )
      else Patch.empty
    }

  private def nestingDepth(tree: Tree): Int =
    // #COMPLETION_DRIVE: Assuming "nesting depth" should count control-flow constructs, not `{}` blocks.
    // #SUGGEST_VERIFY: If you want to also penalize nested local defs/classes, add them as +1 nodes here.
    tree match {
      case _: Defn.Def | _: Defn.Class | _: Defn.Object | _: Defn.Trait | _: Defn.Enum =>
        0
      case Term.If.After_4_4_0(_, thenp, elsep, _) =>
        1 + math.max(nestingDepth(thenp), nestingDepth(elsep))
      case Term.Match.After_4_9_9(_, casesBlock, _) =>
        1 + casesBlock.cases.map(nestingDepth).maxOption.getOrElse(0)
      case Term.Try.After_4_9_9(expr, catchp, finallyp) =>
        val catches = catchp.map(nestingDepth).maxOption.getOrElse(0)
        val fin     = finallyp.map(nestingDepth).getOrElse(0)
        1 + List(nestingDepth(expr), catches, fin).max
      case Term.For.After_4_9_9(enumsBlock, body) =>
        val enumsDepth = enumsBlock.enums.map(nestingDepth).maxOption.getOrElse(0)
        1 + math.max(enumsDepth, nestingDepth(body))
      case Term.ForYield.After_4_9_9(enumsBlock, body) =>
        val enumsDepth = enumsBlock.enums.map(nestingDepth).maxOption.getOrElse(0)
        1 + math.max(enumsDepth, nestingDepth(body))
      case Term.While(_, body) =>
        1 + nestingDepth(body)
      case Term.Do(body, _) =>
        1 + nestingDepth(body)
      case other =>
        other.children.map(nestingDepth).maxOption.getOrElse(0)
    }
}
