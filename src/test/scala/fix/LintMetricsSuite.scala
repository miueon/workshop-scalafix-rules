package fix

import munit.FunSuite
import java.nio.file.Paths

import scala.meta._
import scala.meta.dialects

final class LintMetricsSuite extends FunSuite {

  private val exemptObjectMethodNames: List[String] =
    LintMetricsConfig.default.exemptObjectMethodNames

  private def parseSource(code: String): Source = {
    implicit val dialect: Dialect = dialects.Scala3
    code.parse[Source].get
  }

  test("reasoned file-length override affects only the listed file and first match wins") {
    val overrides = List(
      LintMetricsFileLinesOverride("glob:**/render/RecursiveRenderer.scala", 2800, "One recursive authority"),
      LintMetricsFileLinesOverride("glob:**/render/RecursiveRenderer.scala", 2900, "Later entry")
    )
    assertEquals(
      LintMetricsOps.maxFileLinesForFile(Some(Paths.get("src/render/RecursiveRenderer.scala")), 1500, overrides), 2800
    )
    assertEquals(LintMetricsOps.maxFileLinesForFile(Some(Paths.get("src/render/OtherRenderer.scala")), 1500, overrides),
      1500)
    assertEquals(LintMetricsOps.maxFileLinesForFile(None, 1500, overrides), 1500)
  }

  test("file-length override requires an explicit non-empty reason") {
    val invalid = LintMetricsConfig.default.copy(
      maxFileLinesOverrides = List(LintMetricsFileLinesOverride("glob:**/RecursiveRenderer.scala", 2800, " "))
    )
    assert(LintMetricsOps.validate(invalid).isNotOk)
    assert(LintMetricsOps.validate(
      invalid.copy(maxFileLinesOverrides = invalid.maxFileLinesOverrides.map(_.copy(reason = "One recursive authority")))
    ).isOk)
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
