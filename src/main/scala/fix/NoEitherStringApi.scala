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

final case class NoEitherStringApiConfig(
  severity: String,
  excludePaths: List[String]
)

object NoEitherStringApiConfig {
  val default: NoEitherStringApiConfig =
    NoEitherStringApiConfig(
      severity = "warning",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      )
    )

  implicit val surface: Surface[NoEitherStringApiConfig] =
    metaconfig.generic.deriveSurface[NoEitherStringApiConfig]

  implicit val decoder: ConfDecoder[NoEitherStringApiConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoEitherStringApi(config: NoEitherStringApiConfig)
extends SyntacticRule("NoEitherStringApi") {

  def this() = this(NoEitherStringApiConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoEitherStringApi")(this.config)
      .andThen(NoEitherStringApiOps.validate)
      .map(newConfig => new NoEitherStringApi(newConfig))

  override def fix(implicit doc: SyntacticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.docPath(doc)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoEitherStringApiOps.collect(doc.tree, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoEitherStringApiOps {

  def validate(config: NoEitherStringApiConfig): Configured[NoEitherStringApiConfig] =
    RepoLintRuleSupport
      .severityFromString("NoEitherStringApi", config.severity)
      .map(_ => config)

  def collect(tree: Tree, config: NoEitherStringApiConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    collectApiStats(sourceStats(tree), severity)
  }

  private def collectApiStats(stats: List[Stat], severity: scalafix.lint.LintSeverity): List[Diagnostic] =
    stats.flatMap {
      case pkg: Pkg =>
        collectApiStats(pkg.stats, severity)
      case traitDef: Defn.Trait if isVisible(traitDef.mods) =>
        collectApiStats(traitDef.templ.body.stats, severity)
      case classDef: Defn.Class if isVisible(classDef.mods) =>
        collectApiStats(classDef.templ.body.stats, severity)
      case objectDef: Defn.Object if isVisible(objectDef.mods) =>
        collectApiStats(objectDef.templ.body.stats, severity)
      case enumDef: Defn.Enum if isVisible(enumDef.mods) =>
        collectApiStats(enumDef.templ.body.stats, severity)
      case decl: Decl.Def if isVisible(decl.mods) =>
        lintMemberSignature(decl.name.pos, decl.name.value, memberTypes(decl), severity)
      case defn: Defn.Def if isVisible(defn.mods) =>
        lintMemberSignature(defn.name.pos, defn.name.value, memberTypes(defn), severity)
      case decl: Decl.Val if isVisible(decl.mods) =>
        lintMemberSignature(decl.pos, "val", List(decl.decltpe), severity)
      case defn: Defn.Val if isVisible(defn.mods) =>
        defn.decltpe.toList.flatMap(tpe => lintMemberSignature(tpe.pos, "val", List(tpe), severity))
      case decl: Decl.Var if isVisible(decl.mods) =>
        lintMemberSignature(decl.pos, "var", List(decl.decltpe), severity)
      case defn: Defn.Var if isVisible(defn.mods) =>
        defn.decltpe.toList.flatMap(tpe => lintMemberSignature(tpe.pos, "var", List(tpe), severity))
      case typeDecl: Defn.Type if isVisible(typeDecl.mods) =>
        lintMemberSignature(typeDecl.name.pos, typeDecl.name.value, List(typeDecl.body), severity)
      case _ =>
        Nil
    }

  private def lintMemberSignature(
    pos: Position,
    memberName: String,
    types: List[Type],
    severity: scalafix.lint.LintSeverity
  ): List[Diagnostic] =
    if (types.exists(containsEitherString)) List(diagnostic(pos, memberName, severity))
    else Nil

  private def diagnostic(pos: Position, memberName: String, severity: scalafix.lint.LintSeverity): Diagnostic =
    Diagnostic(
      id = "",
      message =
        s"Public API `$memberName` exposes `Either[String, _]`. Use a typed error ADT instead of raw String errors.",
      position = pos,
      severity = severity
    )

  @nowarn("cat=deprecation")
  private def memberTypes(decl: Decl.Def): List[Type] =
    decl.paramClauses.toList.flatMap(_.values.toList).flatMap(_.decltpe.toList) ::: List(decl.decltpe)

  @nowarn("cat=deprecation")
  private def memberTypes(defn: Defn.Def): List[Type] =
    defn.paramClauses.toList.flatMap(_.values.toList).flatMap(_.decltpe.toList) ::: defn.decltpe.toList

  private def isVisible(mods: List[Mod]): Boolean =
    !mods.exists {
      case _: Mod.Private   => true
      case _: Mod.Protected => true
      case _                => false
    }

  private def sourceStats(tree: Tree): List[Stat] =
    tree match {
      case source: Source => source.stats
      case _              => Nil
    }

  private def containsEitherString(tpe: Type): Boolean =
    tpe.collect {
      case Type.Apply(eitherType, stringType :: _)
        if isEitherType(eitherType) && isStringType(stringType) =>
        ()
    }.nonEmpty

  private def isEitherType(tpe: Type): Boolean =
    tpe match {
      case Type.Name("Either")                 => true
      case Type.Select(_, Type.Name("Either")) => true
      case _                                   => false
    }

  private def isStringType(tpe: Type): Boolean =
    tpe match {
      case Type.Name("String")                 => true
      case Type.Select(_, Type.Name("String")) => true
      case _                                   => false
    }
}
