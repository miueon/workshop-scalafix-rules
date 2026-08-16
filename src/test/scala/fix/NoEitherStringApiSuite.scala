package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoEitherStringApiSuite extends FunSuite {

  private val config: NoEitherStringApiConfig =
    NoEitherStringApiConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoEitherStringApiOps.collect(tree, config).length
  }

  test("positive: public def returning Either[String, A] is linted") {
    val code =
      """object Example:
        |  def parse(raw: String): Either[String, Int] = Right(raw.length)
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: wrapped public API return type is linted") {
    val code =
      """trait WeatherClient[F[_]]:
        |  def current(city: String): F[Either[String, Double]]
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: public type alias exposing Either[String, A] is linted") {
    val code =
      """object Example:
        |  type Result[A] = Either[String, A]
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: typed error ADT return type is accepted") {
    val code =
      """enum ApiError:
        |  case Invalid
        |
        |object Example:
        |  def parse(raw: String): Either[ApiError, Int] = Right(raw.length)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("negative: private helper returning Either[String, A] is accepted") {
    val code =
      """object Example:
        |  private def parse(raw: String): Either[String, Int] = Right(raw.length)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: local helper returning Either[String, A] is accepted") {
    val code =
      """object Example:
        |  def program(raw: String): Int =
        |    def parseLocal(value: String): Either[String, Int] = Right(value.length)
        |    parseLocal(raw).fold(_ => 0, identity)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
