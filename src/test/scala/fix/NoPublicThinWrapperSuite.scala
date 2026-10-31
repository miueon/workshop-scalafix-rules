package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects
import scala.meta.internal.{semanticdb => sdb}
import scalafix.v1.{SemanticDocBridge, SemanticDocument}

final class NoPublicThinWrapperSuite extends FunSuite {

  private val config: NoPublicThinWrapperConfig =
    NoPublicThinWrapperConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String, overrides: List[String] = Nil): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    val definitions               = tree.collect { case definition: Defn.Def => definition.name }
    val occurrences               = definitions.map { name =>
      sdb.SymbolOccurrence(
        Some(sdb.Range(name.pos.startLine, name.pos.startColumn, name.pos.endLine, name.pos.endColumn)),
        s"example/Service#${name.value}().",
        sdb.SymbolOccurrence.Role.DEFINITION
      )
    }
    val symbols = definitions.map { name =>
      sdb.SymbolInformation(
        symbol = s"example/Service#${name.value}().",
        kind = sdb.SymbolInformation.Kind.METHOD,
        overriddenSymbols = overrides
      )
    }
    val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, symbols, occurrences)
    NoPublicThinWrapperOps.collect(doc, config).length
  }

  test("positive: public pass-through method is linted") {
    val code =
      """final class Service(repo: Repo):
        |  def load(id: SessionId) = repo.load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: zero-arg public pass-through method is linted") {
    val code =
      """final class Service(repo: Repo):
        |  def all = repo.all
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("external protocol implementation is not a redundant wrapper") {
    val code = "class Service(repo: Repo) extends Protocol { override def load(id: Int) = repo.load(id) }"
    assertEquals(lintCount(code, List("external/Protocol#load().")), 0)
  }

  test("override spelling without an overridden symbol is still linted") {
    val code = "class Service(repo: Repo) { override def load(id: Int) = repo.load(id) }"
    assertEquals(lintCount(code), 1)
  }

  test("same-owner symbol does not establish an inherited protocol") {
    val code = "class Service(repo: Repo) { def load(id: Int) = repo.load(id) }"
    assertEquals(lintCount(code, List("example/Service#load().")), 1)
  }

  test("negative: wrapper adding logging is accepted") {
    val code =
      """final class Service(repo: Repo):
        |  def load(id: SessionId) =
        |    logger.info("loading") *> repo.load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: private helper is not a public thin wrapper") {
    val code =
      """final class Service(repo: Repo):
        |  private def load(id: SessionId) = repo.load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: methods forwarding transformed args are accepted") {
    val code =
      """final class Service(repo: Repo):
        |  def load(raw: String) = repo.load(raw.trim)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("grace: public methods inside js.Object facade are not linted") {
    val code =
      """@js.native
        |@JSImport("foo", JSImport.Namespace)
        |object FooFacade extends js.Object {
        |  def bar(x: Int): Int = js.native
        |  def baz(s: String): String = js.native
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("grace: public methods inside js.Any facade trait are not linted") {
    val code =
      """@js.native
        |trait FooInstance extends js.Any {
        |  def doThing(x: Int): Unit = js.native
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
