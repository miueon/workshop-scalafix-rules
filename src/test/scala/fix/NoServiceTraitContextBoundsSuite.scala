package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoServiceTraitContextBoundsSuite extends FunSuite {

  private val config: NoServiceTraitContextBoundsConfig =
    NoServiceTraitContextBoundsConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoServiceTraitContextBoundsOps.collect(tree, config).length
  }

  test("positive: service algebra trait with context bound is linted") {
    val code =
      """trait ChatModeRepo[F[_]: MonadCancelThrow] {
        |  def listModes: F[Vector[String]]
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("negative: service algebra trait without context bound is accepted") {
    val code =
      """trait ChatModeRepo[F[_]] {
        |  def listModes: F[Vector[String]]
        |}
        |
        |object ChatModeRepo {
        |  def make[F[_]: MonadCancelThrow](xa: String): ChatModeRepo[F] = ???
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: non-higher-kinded type parameter context bound is accepted") {
    val code =
      """trait Codec[A: Ordering] {
        |  def encode(a: A): String
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: Scala 3 inline members do not crash traversal") {
    val code =
      """trait SchemaAutoFields[F[_]] {
        |  inline def derived[A]: String = "schema"
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }
}
