package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoSingleUsePassthroughHelperSuite extends FunSuite {

  private val config: NoSingleUsePassthroughHelperConfig =
    NoSingleUsePassthroughHelperConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoSingleUsePassthroughHelperOps.collect(tree, config).length
  }

  test("positive: private single-use pass-through helper is linted") {
    val code =
      """object Example:
        |  private def load(id: SessionId) = repo.load(id)
        |  def run(id: SessionId) = load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: helper used multiple times is accepted") {
    val code =
      """object Example:
        |  private def load(id: SessionId) = repo.load(id)
        |  def run(id: SessionId) = load(id)
        |  def rerun(id: SessionId) = load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: private helper with real logic is accepted") {
    val code =
      """object Example:
        |  private def load(raw: String) = repo.load(raw.trim)
        |  def run(id: String) = load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: public helper is accepted") {
    val code =
      """object Example:
        |  def load(id: SessionId) = repo.load(id)
        |  def run(id: SessionId) = load(id)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
