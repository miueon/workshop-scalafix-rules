package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoPublicThinWrapperSuite extends FunSuite {

  private val config: NoPublicThinWrapperConfig =
    NoPublicThinWrapperConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoPublicThinWrapperOps.collect(tree, config).length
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
