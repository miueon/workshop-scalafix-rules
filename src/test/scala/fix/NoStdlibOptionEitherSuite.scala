package fix

import metaconfig.Configured
import munit.FunSuite
import scala.meta._
import scala.meta.dialects
import scala.meta.internal.{semanticdb => sdb}
import scalafix.v1._

final class NoStdlibOptionEitherSuite extends FunSuite {

  private val config: NoStdlibOptionEitherConfig =
    NoStdlibOptionEitherConfig.default.copy(
      severity = "error",
      excludePaths = Nil
    )

  private def makeOcc(tree: scala.meta.Tree, sym: String): sdb.SymbolOccurrence =
    sdb.SymbolOccurrence(
      Some(sdb.Range(tree.pos.startLine, tree.pos.startColumn, tree.pos.endLine, tree.pos.endColumn)),
      sym,
      sdb.SymbolOccurrence.Role.REFERENCE
    )

  private def lintCount(
    code: String,
    occurrences: Source => List[sdb.SymbolOccurrence]
  ): Int = {
    implicit val dialect: Dialect      = dialects.Scala3
    val parsed                         = code.parse[Source].get
    implicit val doc: SemanticDocument =
      SemanticDocBridge.makeDoc(code, Nil, occurrences(parsed))
    NoStdlibOptionEitherOps.collect(doc, config).length
  }

  private def termName(parsed: Source, spelling: String): List[Term.Name] =
    parsed.collect { case t: Term.Name if t.value == spelling => t }

  private def typeName(parsed: Source, spelling: String): List[Type.Name] =
    parsed.collect { case t: Type.Name if t.value == spelling => t }

  test("positive: Option type reference is linted by resolved symbol") {
    val code = "object W { def keep: Option[Int] = ??? }"
    assertEquals(
      lintCount(code, parsed => typeName(parsed, "Option").map(makeOcc(_, "scala/Option#"))),
      1
    )
  }

  test("positive: Some constructor and None value are linted") {
    val code = "object W { val a = Some(1); val b = None }"
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "Some").map(makeOcc(_, "scala/Some.apply().")) ++
            termName(parsed, "None").map(makeOcc(_, "scala/None."))
      ),
      2
    )
  }

  test("positive: Some/None match patterns are linted by resolved extractor") {
    val code =
      """object W {
        |  def pick(m: Any): Int = m match
        |    case Some(v) => v.asInstanceOf[Int]
        |    case None    => 0
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "Some").map(makeOcc(_, "scala/Some.")) ++
            termName(parsed, "None").map(makeOcc(_, "scala/None."))
      ),
      2
    )
  }

  test("positive: renamed Either import resolves to the banned symbol (load-bearing alias)") {
    val code =
      """import scala.util.{Either => E}
        |object W { def pick: E[String, Int] = ??? }""".stripMargin
    assertEquals(
      lintCount(code, parsed => typeName(parsed, "E").map(makeOcc(_, "scala/util/Either#"))),
      1
    )
  }

  test("positive: scala/package alias spellings of Either/Left/Right are linted") {
    val code =
      """object W {
        |  def pick: Either[String, Int] = Left("x")
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          typeName(parsed, "Either").map(makeOcc(_, "scala/package.Either#")) ++
            termName(parsed, "Left").map(makeOcc(_, "scala/package.Left."))
      ),
      2
    )
  }

  test("positive: banned conversion methods on the banned types are linted") {
    val code =
      """object W {
        |  def a(e: Any) = e.asInstanceOf[scala.util.Either[String, Int]].toOption
        |  def b(o: Any) = o.asInstanceOf[Option[Int]].toRight(0)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "toOption").map(makeOcc(_, "scala/util/Either#toOption().")) ++
            termName(parsed, "toRight").map(makeOcc(_, "scala/Option#toRight()."))
      ),
      2
    )
  }

  test("negative: foreign js.UndefOr toOption seam read is legal by resolution") {
    val code =
      """object W {
        |  def read(field: scala.scalajs.js.UndefOr[Int]) = field.toOption
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed => termName(parsed, "toOption").map(makeOcc(_, "scala/scalajs/js/|Undef#toOption()."))
      ),
      0
    )
  }

  test("negative: member reads on Option-typed values are legal") {
    val code =
      """object W {
        |  def a(o: Any) = o.asInstanceOf[Option[Int]].map(_ + 1).getOrElse(0)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "map").map(makeOcc(_, "scala/Option#map().")) ++
            termName(parsed, "getOrElse").map(makeOcc(_, "scala/Option#getOrElse()."))
      ),
      0
    )
  }

  test("negative: Maybe.fromOption boundary conversion is legal") {
    val code =
      """object W {
        |  def a(m: Any) = kyo.Maybe.fromOption(m.asInstanceOf[Option[Int]])
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed => termName(parsed, "fromOption").map(makeOcc(_, "kyo/Maybe.fromOption()."))
      ),
      0
    )
  }

  test("negative: banned argument into a foreign callee is exempt (ruling 1936-1 C2a)") {
    val code =
      """object W {
        |  def build(name: String) = TypeExpression.Reference(name, None)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "Reference").map(makeOcc(_, "v2/frontend/TypeExpression.Reference().")) ++
            termName(parsed, "None").map(makeOcc(_, "scala/None."))
      ),
      0
    )
  }

  test("positive: banned argument into a generator-owned callee is linted") {
    val code =
      """object W {
        |  def build(name: String) = Reference(name, None)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "Reference")
            .map(makeOcc(_, "facadecontract/generator/interop/frontend/W.Reference().")) ++
            termName(parsed, "None").map(makeOcc(_, "scala/None."))
      ),
      1
    )
  }

  test("negative: named banned argument into a foreign callee is exempt") {
    val code =
      """object W {
        |  def build(name: String) = TypeExpression.Reference(name, platformOrigin = None)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          termName(parsed, "Reference").map(makeOcc(_, "v2/frontend/TypeExpression.Reference().")) ++
            termName(parsed, "None").map(makeOcc(_, "scala/None."))
      ),
      0
    )
  }

  test("negative: banned type spelling a foreign override signature is exempt (C2b)") {
    val code =
      """object Main extends caseapp.core.app.CommandsEntryPoint[Main] {
        |  override def defaultCommand: Option[caseapp.core.app.Command[?]] = ???
        |}""".stripMargin
    assertEquals(
      lintCount(code, parsed => typeName(parsed, "Option").map(makeOcc(_, "scala/Option#"))),
      0
    )
  }

  test("positive: banned value in an override body is linted even when the signature is exempt") {
    val code =
      """object Main extends caseapp.core.app.CommandsEntryPoint[Main] {
        |  override def defaultCommand: Option[caseapp.core.app.Command[?]] = Some(Root)
        |}""".stripMargin
    assertEquals(
      lintCount(
        code,
        parsed =>
          typeName(parsed, "Option").map(makeOcc(_, "scala/Option#")) ++
            termName(parsed, "Some").map(makeOcc(_, "scala/Some."))
      ),
      1
    )
  }

  test("negative: scala.None-shaped foreign symbol is not banned by over-broad prefix") {
    val code = "object W { val missing = NoneSentinel }"
    assertEquals(
      lintCount(code, parsed => termName(parsed, "NoneSentinel").map(makeOcc(_, "pkg/NoneSentinel."))),
      0
    )
  }

  test("validate rejects an unknown severity") {
    val bad = config.copy(severity = "fatal")
    NoStdlibOptionEitherOps.validate(bad) match {
      case _: Configured.NotOk => ()
      case other               => fail(s"expected NotOk, got $other")
    }
  }
}
