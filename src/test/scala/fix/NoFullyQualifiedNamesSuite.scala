package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NoFullyQualifiedNamesSuite extends FunSuite {

  private val config: NoFullyQualifiedNamesConfig =
    NoFullyQualifiedNamesConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NoFullyQualifiedNamesOps.collect(tree, config).length
  }

  test("positive: fully-qualified term reference is linted") {
    val code =
      """object Example:
        |  val locale = java.util.Locale.ROOT
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: fully-qualified type reference is linted") {
    val code =
      """object Example:
        |  val parsed: scala.util.Try[Int] = scala.util.Try(1)
        |""".stripMargin
    assertEquals(lintCount(code), 2)
  }

  test("negative: imported reference is accepted") {
    val code =
      """import java.util.Locale
        |
        |object Example:
        |  val locale = Locale.ROOT
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("near miss: local lowercase selector chain is accepted") {
    val code =
      """object Example:
        |  val value = queryClient.get(key)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  // NOTE: this case passed even while the importer bug was live -- `scala.util` has no
  // capitalized segment, so `isCandidate` rejected it for an unrelated reason. Kept, but the
  // capitalized-qualifier cases below are the ones that actually exercise the importer skip.
  test("false positive regression: import statements are ignored") {
    val code =
      """import scala.util.Try
        |
        |object Example:
        |  val value = Try(1)
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: wildcard import off a capitalized qualifier is ignored") {
    val code =
      """import com.raquo.laminar.api.L
        |import com.raquo.laminar.api.L.*
        |
        |object Example:
        |  val node = div()
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("false positive regression: deep import through capitalized objects is ignored") {
    val code =
      """import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
        |
        |object Example:
        |  val ec = queue
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("positive: skipping importers does not mask a fully-qualified use in code") {
    val code =
      """import com.raquo.laminar.api.L.*
        |
        |object Example:
        |  val locale = java.util.Locale.ROOT
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("positive: renamed importee does not suppress a fully-qualified use elsewhere") {
    val code =
      """import scala.collection.immutable.{Vector => Vec}
        |
        |object Example:
        |  val parsed: scala.util.Try[Int] = scala.util.Try(1)
        |""".stripMargin
    assertEquals(lintCount(code), 2)
  }
}
