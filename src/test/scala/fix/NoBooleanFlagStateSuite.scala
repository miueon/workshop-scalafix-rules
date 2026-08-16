package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoBooleanFlagStateSuite extends FunSuite {

  private val config: NoBooleanFlagStateConfig =
    NoBooleanFlagStateConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoBooleanFlagStateOps.collect(tree, config).length
  }

  test("positive: mutable boolean with literal value is linted") {
    val code =
      """object Example:
        |  var done = false
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: mutable boolean declaration is linted") {
    val code =
      """object Example:
        |  var done: Boolean = compute
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: immutable boolean is accepted") {
    val code =
      """object Example:
        |  val done = false
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: mutable non-boolean is accepted") {
    val code =
      """object Example:
        |  var retries = 0
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: immutable boolean parameter is accepted") {
    val code =
      """final class Example(isDone: Boolean)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
