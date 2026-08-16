package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoErrorToOptionSwallowingSuite extends FunSuite {

  private val config: NoErrorToOptionSwallowingConfig =
    NoErrorToOptionSwallowingConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoErrorToOptionSwallowingOps.collect(tree, config).length
  }

  test("positive: Try.toOption is linted") {
    val code =
      """import scala.util.Try
        |
        |object Example:
        |  val parsed = Try("1".toInt).toOption
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: Either-style refined constructor toOption is linted") {
    val code =
      """object SessionId:
        |  def either(raw: String): Either[String, String] = Right(raw)
        |
        |object Example:
        |  val sessionIdOpt = SessionId.either("abc").toOption
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: Circe cursor decode toOption is linted") {
    val code =
      """object Example:
        |  val nameOpt = cursor.get[String]("name").toOption
        |  val values = cursor.downField("values").as[Vector[String]].toOption
        |""".stripMargin
    assertEquals(lintCount(code), 2)
  }

  test("negative: plain optional value toOption is accepted") {
    val code =
      """object Example:
        |  val jsValueOpt = jsValue.toOption
        |  val fieldOpt = msg.text.toOption
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: Option conversion without error-bearing receiver is accepted") {
    val code =
      """object Example:
        |  val valueOpt = Option("abc")
        |  val either = valueOpt.toRight("missing")
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
