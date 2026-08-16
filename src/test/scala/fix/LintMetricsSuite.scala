package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class LintMetricsSuite extends FunSuite {

  private val exemptObjectMethodNames: List[String] =
    LintMetricsConfig.default.exemptObjectMethodNames

  private def parseSource(code: String): Source = {
    implicit val dialect: Dialect = dialects.Scala3
    code.parse[Source].get
  }

  test("repo-standard object factory method is exempt") {
    val code =
      """object ChatModeRepo {
        |  def make[F[_]](
        |      depA: String,
        |      depB: String
        |  ): String =
        |    if depA.nonEmpty then
        |      if depB.nonEmpty then
        |        depA + depB
        |      else depA
        |    else depB
        |}
        |""".stripMargin

    val tree = parseSource(code)

    assertEquals(
      LintMetricsOps.exemptObjectMethods(tree, exemptObjectMethodNames).map(_.name.value),
      List("make")
    )
  }

  test("non-constructor object method is not exempt") {
    val code =
      """object ChatModeRepo {
        |  def process[F[_]](
        |      depA: String,
        |      depB: String
        |  ): String =
        |    if depA.nonEmpty then
        |      if depB.nonEmpty then
        |        depA + depB
        |      else depA
        |    else depB
        |}
        |""".stripMargin

    val tree = parseSource(code)

    assert(
      LintMetricsOps.exemptObjectMethods(tree, exemptObjectMethodNames).isEmpty
    )
  }

  test("class method named make is not exempt") {
    val code =
      """final class ChatModeRepo {
        |  def make[F[_]](
        |      depA: String,
        |      depB: String
        |  ): String =
        |    if depA.nonEmpty then
        |      if depB.nonEmpty then
        |        depA + depB
        |      else depA
        |    else depB
        |}
        |""".stripMargin

    val tree = parseSource(code)

    assert(
      LintMetricsOps.exemptObjectMethods(tree, exemptObjectMethodNames).isEmpty
    )
  }
}
