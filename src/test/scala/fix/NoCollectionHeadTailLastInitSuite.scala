package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoCollectionHeadTailLastInitSuite extends FunSuite {

  private val config: NoCollectionHeadTailLastInitConfig =
    NoCollectionHeadTailLastInitConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoCollectionHeadTailLastInitOps.collect(tree, config).length
  }

  test("positive: plural receiver head is linted") {
    val code =
      """object Example:
        |  val first = sessions.head
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: list constructor last is linted") {
    val code =
      """object Example:
        |  val lastValue = List(1, 2, 3).last
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: NonEmptyList head is accepted") {
    val code =
      """object Example:
        |  val first = errorsNel.head
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: non-collection receiver is accepted") {
    val code =
      """object Example:
        |  val head = workflow.head
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: total collection alternatives are accepted") {
    val code =
      """object Example:
        |  val first = sessions.headOption
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
