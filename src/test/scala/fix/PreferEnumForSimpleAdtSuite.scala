package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class PreferEnumForSimpleAdtSuite extends FunSuite {

  private val config: PreferEnumForSimpleAdtConfig =
    PreferEnumForSimpleAdtConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    PreferEnumForSimpleAdtOps.collect(tree, config).length
  }

  test("positive: sealed trait with case objects is linted") {
    val code =
      """sealed trait Status
        |case object Ready extends Status
        |case object Done extends Status
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: enum declaration is not linted") {
    val code =
      """enum Status:
        |  case Ready, Done
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: sealed trait with members is accepted") {
    val code =
      """sealed trait Status:
        |  def render: String
        |case object Ready extends Status:
        |  val render = "ready"
        |case object Done extends Status:
        |  val render = "done"
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: single case object is accepted") {
    val code =
      """sealed trait Status
        |case object Ready extends Status
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
