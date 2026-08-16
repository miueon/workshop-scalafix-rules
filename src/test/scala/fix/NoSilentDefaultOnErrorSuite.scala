package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoSilentDefaultOnErrorSuite extends FunSuite {

  private val config: NoSilentDefaultOnErrorConfig =
    NoSilentDefaultOnErrorConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoSilentDefaultOnErrorOps.collect(tree, config).length
  }

  test("positive: Try getOrElse default is linted") {
    val code =
      """object Example:
        |  val port = Try(raw.toInt).getOrElse(8080)
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: parse toOption getOrElse default is linted") {
    val code =
      """object Example:
        |  val mode = ModeId.either(raw).toOption.getOrElse(defaultMode)
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: Option default is accepted") {
    val code =
      """object Example:
        |  val port = cfg.get("port").getOrElse("8080")
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: explicit either match is accepted") {
    val code =
      """object Example:
        |  val port = Try(raw.toInt) match
        |    case scala.util.Success(value) => value
        |    case scala.util.Failure(err)   => throw err
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: non-error getOrElse chain is accepted") {
    val code =
      """object Example:
        |  val port = defaults.port.map(_.trim).getOrElse("8080")
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
