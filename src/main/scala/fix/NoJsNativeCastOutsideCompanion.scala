package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface
import java.nio.file.Path
import java.util.concurrent.ConcurrentHashMap
import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1._

final case class NoJsNativeCastOutsideCompanionConfig(
  severity: String,
  excludePaths: List[String]
)

object NoJsNativeCastOutsideCompanionConfig {
  val default: NoJsNativeCastOutsideCompanionConfig =
    NoJsNativeCastOutsideCompanionConfig(
      severity = "error",
      excludePaths = List("glob:**/src_managed/**")
    )

  implicit val surface: Surface[NoJsNativeCastOutsideCompanionConfig] =
    metaconfig.generic.deriveSurface[NoJsNativeCastOutsideCompanionConfig]

  implicit val decoder: ConfDecoder[NoJsNativeCastOutsideCompanionConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoJsNativeCastOutsideCompanion(config: NoJsNativeCastOutsideCompanionConfig)
    extends SemanticRule("NoJsNativeCastOutsideCompanion") {

  def this() = this(NoJsNativeCastOutsideCompanionConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoJsNativeCastOutsideCompanion")(this.config)
      .andThen(NoJsNativeCastOutsideCompanionOps.validate)
      .map(newConfig => new NoJsNativeCastOutsideCompanion(newConfig))

  override def fix(implicit doc: SemanticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.inputPath(doc.input)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoJsNativeCastOutsideCompanionOps.collect(doc, config).map(Patch.lint).asPatch
  }
}

private[fix] case class SymbolInfoView(
  displayName: String,
  isTypeParameter: Boolean,
  isObject: Boolean,
  hasNativeAnnotation: Boolean,
  hasNativeBound: Boolean
)

private[fix] object NoJsNativeCastOutsideCompanionOps {

  private val sdbCache = new ConcurrentHashMap[String, Option[SymbolInfoView]]()

  def validate(config: NoJsNativeCastOutsideCompanionConfig): Configured[NoJsNativeCastOutsideCompanionConfig] =
    RepoLintRuleSupport
      .severityFromString("NoJsNativeCastOutsideCompanion", config.severity)
      .map(_ => config)

  def collect(implicit doc: SemanticDocument, config: NoJsNativeCastOutsideCompanionConfig): List[Diagnostic] = {
    val severity = RepoLintRuleSupport.severityUnsafe(config.severity)
    val diagnostics = List.newBuilder[Diagnostic]

    doc.tree.traverse {
      case term @ Term.ApplyType(Term.Select(_, Term.Name("asInstanceOf")), List(tpe)) =>
        checkCast(term, tpe, severity).foreach(diagnostics += _)
      case term @ Term.ApplyType(Term.Name("asInstanceOf"), List(tpe)) =>
        checkCast(term, tpe, severity).foreach(diagnostics += _)
    }

    diagnostics.result()
  }

  private def checkCast(
    castTerm: Term,
    tpe: Type,
    severity: scalafix.lint.LintSeverity
  )(implicit doc: SemanticDocument): Option[Diagnostic] = {
    val constituents = topLevelConstituents(tpe)

    // Compound targets (union, intersection, refinement, with) with any native constituent
    if (constituents.length > 1) {
      val hasNativeConstituent = constituents.exists { c =>
        val sym = typeHeadSymbol(c)
        val (_, infoOpt) = dealias(sym)
        infoOpt.exists(info => info.hasNativeAnnotation || info.hasNativeBound)
      }
      if (hasNativeConstituent) {
        return Some(
          Diagnostic(
            id = "",
            message =
              s"Unsafe cast to compound type `${tpe.syntax}` containing `@js.native` constituent. Representation introduction must be owned by the target type's companion object.",
            position = castTerm.pos,
            severity = severity
          )
        )
      } else {
        return None
      }
    }

    // Single target type
    val targetType = constituents.head
    val sym = typeHeadSymbol(targetType)
    val (dealiasedSym, infoOpt) = dealias(sym)

    infoOpt match {
      case None =>
        None

      case Some(info) if info.isTypeParameter =>
        // Abstract type parameter with native upper bound
        if (info.hasNativeBound) {
          Some(
            Diagnostic(
              id = "",
              message =
                s"Unsafe cast to abstract type parameter `${tpe.syntax}` with `@js.native` upper bound. Representation introduction must be owned by the target type's companion object.",
              position = castTerm.pos,
              severity = severity
            )
          )
        } else {
          None
        }

      case Some(info) if info.hasNativeAnnotation =>
        if (isFrameworkJsLibraryType(dealiasedSym)) {
          None // Framework-native runtime primitives (scala.scalajs.js.*) have no user companion boundary
        } else if (info.isObject || dealiasedSym.value.endsWith(".")) {
          // Native singleton/object target: no separate companion construction boundary
          Some(
            Diagnostic(
              id = "",
              message =
                s"Unsafe cast to `@js.native` singleton object `${tpe.syntax}`. Native singletons have no companion construction boundary.",
              position = castTerm.pos,
              severity = severity
            )
          )
        } else {
          // Native class or trait: companion object has symbol ending in '.'
          val companionSym = Symbol(dealiasedSym.value.stripSuffix("#") + ".")
          if (isEnclosedByCompanion(castTerm, companionSym)) {
            None // Permitted: inside companion boundary
          } else {
            Some(
              Diagnostic(
                id = "",
                message =
                  s"Unsafe cast to `@js.native` type `${info.displayName}` outside its companion object. Native representation introduction must be internalized in the companion.",
                position = castTerm.pos,
                severity = severity
              )
            )
          }
        }

      case Some(_) =>
        None
    }
  }

  /** Recursively decomposes union, intersection, with, and refinement types into top-level constituents. */
  private def topLevelConstituents(tpe: Type): List[Type] = tpe match {
    case Type.ApplyInfix(lhs, Type.Name("&" | "|"), rhs) =>
      topLevelConstituents(lhs) ++ topLevelConstituents(rhs)
    case Type.With(lhs, rhs) =>
      topLevelConstituents(lhs) ++ topLevelConstituents(rhs)
    case Type.Refine(Some(base), _) =>
      topLevelConstituents(base)
    case other =>
      List(other)
  }

  /**
   * Resolves the primary head symbol of a type expression.
   * For `Option[NativeFacade]`, returns the symbol of `Option`, not the type argument `NativeFacade`.
   */
  private def typeHeadSymbol(tpe: Type)(implicit doc: SemanticDocument): Symbol = tpe match {
    case Type.Apply(fun, _) =>
      typeHeadSymbol(fun)
    case Type.Select(_, name) =>
      name.symbol
    case Type.Name(_) =>
      tpe.symbol
    case _ =>
      tpe.symbol
  }

  /** Recursively dealiases type aliases to find the underlying symbol and its SymbolInformation. */
  private def dealias(sym: Symbol)(implicit doc: SemanticDocument): (Symbol, Option[SymbolInfoView]) = {
    def loop(current: Symbol, visited: Set[Symbol]): (Symbol, Option[SymbolInfoView]) = {
      if (visited.contains(current)) (current, resolveInfo(current))
      else resolveInfo(current) match {
        case Some(info) if !info.isTypeParameter =>
          // Check if doc.info provides a type alias TypeSignature
          doc.info(current).flatMap(_.signature match {
            case TypeSignature(Nil, _, upper) =>
              upper match {
                case TypeRef(_, targetSym, _) if targetSym != current =>
                  Some(targetSym)
                case _ =>
                  None
              }
            case _ =>
              None
          }) match {
            case Some(targetSym) => loop(targetSym, visited + current)
            case None => (current, Some(info))
          }
        case other =>
          (current, other)
      }
    }
    loop(sym, Set.empty)
  }

  private def resolveInfo(sym: Symbol)(implicit doc: SemanticDocument): Option[SymbolInfoView] = {
    doc.info(sym) match {
      case Some(info) =>
        Some(SymbolInfoView(
          displayName = info.displayName,
          isTypeParameter = info.isTypeParameter,
          isObject = info.isObject,
          hasNativeAnnotation = isJsNative(info),
          hasNativeBound = hasNativeUpperBound(info)
        ))
      case None =>
        lookupSemanticdbInfo(sym, doc)
    }
  }

  private def lookupSemanticdbInfo(sym: Symbol, doc: SemanticDocument): Option[SymbolInfoView] = {
    val symVal = sym.value
    val cached = sdbCache.get(symVal)
    if (cached != null) return cached

    val res: Option[SymbolInfoView] = RepoLintRuleSupport.inputPath(doc.input).flatMap { path =>
      findTargetDir(path).flatMap { targetDir =>
        val cleanName = symVal.takeWhile(c => c != '#' && c != '.').replace('/', java.io.File.separatorChar)
        val relPattern = cleanName + ".scala.semanticdb"
        findSemanticdbFile(targetDir, relPattern).flatMap { sdbFile =>
          try {
            val bytes = java.nio.file.Files.readAllBytes(sdbFile)
            val textDoc = scala.meta.internal.semanticdb.TextDocuments.parseFrom(bytes).documents.headOption
            textDoc.flatMap(_.symbols.find(_.symbol == symVal)).map { sdbInfo =>
              val isNative = sdbInfo.annotations.exists { ann =>
                ann.tpe match {
                  case scala.meta.internal.semanticdb.TypeRef(_, annSym, _) =>
                    val v = annSym
                    v == "scala/scalajs/js/native#" ||
                    v == "scala/scalajs/js/package.native#" ||
                    (v.contains("scala/scalajs/js/") && v.endsWith("native#"))
                  case _ =>
                    false
                }
              }
              SymbolInfoView(
                displayName = sdbInfo.displayName,
                isTypeParameter = sdbInfo.kind == scala.meta.internal.semanticdb.SymbolInformation.Kind.TYPE_PARAMETER,
                isObject = sdbInfo.kind == scala.meta.internal.semanticdb.SymbolInformation.Kind.OBJECT,
                hasNativeAnnotation = isNative,
                hasNativeBound = false
              )
            }
          } catch {
            case _: Throwable => None
          }
        }
      }
    }

    sdbCache.put(symVal, res)
    res
  }

  private def findTargetDir(start: Path): Option[Path] = {
    var curr = start.getParent
    while (curr != null) {
      val target = curr.resolve("target")
      if (java.nio.file.Files.isDirectory(target)) return Some(target)
      val buildSbt = curr.resolve("build.sbt")
      if (java.nio.file.Files.isRegularFile(buildSbt)) {
        val t = curr.resolve("target")
        return Some(t)
      }
      curr = curr.getParent
    }
    None
  }

  private def findSemanticdbFile(targetDir: Path, relPattern: String): Option[Path] = {
    try {
      val stream = java.nio.file.Files.walk(targetDir)
      try {
        val it = stream.filter(p => p.toString.endsWith(relPattern)).iterator()
        if (it.hasNext) Some(it.next()) else None
      } finally {
        stream.close()
      }
    } catch {
      case _: Throwable => None
    }
  }

  /** Checks if SymbolInformation carries the @js.native annotation. */
  private def isJsNative(info: SymbolInformation): Boolean = {
    info.annotations.exists { ann =>
      ann.tpe match {
        case TypeRef(_, annSym, _) =>
          val v = annSym.value
          v == "scala/scalajs/js/native#" ||
          v == "scala/scalajs/js/package.native#" ||
          (v.contains("scala/scalajs/js/") && v.endsWith("native#"))
        case _ =>
          false
      }
    }
  }

  /**
   * Framework-native library types in `scala.scalajs.js` package (e.g. js.Dynamic, js.Promise, js.Any, js.Object)
   * are language/runtime primitives of Scala.js, not facade types. They have no separate user-definable companion
   * boundary and are exempted per AGENTS.md rule escape hatches.
   */
  private def isFrameworkJsLibraryType(sym: Symbol): Boolean =
    sym.value.startsWith("scala/scalajs/js/")

  private def hasNativeUpperBound(info: SymbolInformation)(implicit doc: SemanticDocument): Boolean = {
    info.signature match {
      case TypeSignature(_, _, upperBound) =>
        typeContainsJsNative(upperBound)
      case _ =>
        false
    }
  }

  private def typeContainsJsNative(semType: SemanticType)(implicit doc: SemanticDocument): Boolean = {
    semType match {
      case TypeRef(_, boundSym, _) =>
        val (_, infoOpt) = dealias(boundSym)
        infoOpt.exists(info => info.hasNativeAnnotation || info.hasNativeBound)
      case UnionType(types) =>
        types.exists(typeContainsJsNative)
      case IntersectionType(types) =>
        types.exists(typeContainsJsNative)
      case WithType(types) =>
        types.exists(typeContainsJsNative)
      case StructuralType(tpe, _) =>
        typeContainsJsNative(tpe)
      case _ =>
        false
    }
  }

  /**
   * Checks if a cast tree position is lexically or symbolically enclosed by the companion object.
   * Matches nested helper methods and nested objects inside the companion via owner chain.
   */
  private def isEnclosedByCompanion(
    castTerm: Term,
    companionSym: Symbol
  )(implicit doc: SemanticDocument): Boolean = {
    var curr: Tree = castTerm.parent.orNull
    while (curr != null) {
      curr match {
        case obj: Defn.Object if obj.symbol == companionSym || obj.symbol.value == companionSym.value =>
          return true
        case defn: Defn =>
          val sym = defn.symbol
          if (hasOwner(sym, companionSym)) return true
        case _ =>
      }
      curr = curr.parent.orNull
    }
    false
  }

  private def hasOwner(sym: Symbol, targetOwner: Symbol)(implicit doc: SemanticDocument): Boolean = {
    def loop(curr: Symbol, visited: Set[Symbol]): Boolean = {
      if (curr.isNone || curr.value.isEmpty || visited.contains(curr)) false
      else if (curr == targetOwner || curr.value == targetOwner.value) true
      else doc.info(curr) match {
        case Some(info) => loop(info.owner, visited + curr)
        case None => loop(curr.owner, visited + curr)
      }
    }
    loop(sym, Set.empty)
  }
}
