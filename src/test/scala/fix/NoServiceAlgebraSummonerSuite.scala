package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoServiceAlgebraSummonerSuite extends FunSuite {

  private val config: NoServiceAlgebraSummonerConfig =
    NoServiceAlgebraSummonerConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoServiceAlgebraSummonerOps.collect(tree, config).length
  }

  test("positive: service algebra summoner apply is linted") {
    val code =
      """trait SessionRepo[F[_]]
        |object SessionRepo:
        |  def apply[F[_]: SessionRepo]: SessionRepo[F] = summon
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: make constructor is accepted") {
    val code =
      """trait SessionRepo[F[_]]
        |object SessionRepo:
        |  def make[F[_]: MonadCancelThrow](xa: Xa): SessionRepo[F] = ???
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: capability summoner is accepted") {
    val code =
      """trait Logger[F[_]]
        |object Logger:
        |  def apply[F[_]: Logger]: Logger[F] = summon
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: non-summon body is accepted") {
    val code =
      """trait SessionRepo[F[_]]
        |object SessionRepo:
        |  def apply[F[_]: SessionRepo]: SessionRepo[F] = cached
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
