package fix

import munit.FunSuite

import scala.meta._
import scala.meta.dialects

final class NamedFunctionTypeParamsSuite extends FunSuite {

  private val config: NamedFunctionTypeParamsConfig =
    NamedFunctionTypeParamsConfig.default.copy(
      severity = "warning",
      excludePaths = Nil
    )

  private def lintCount(code: String): Int = {
    implicit val dialect: Dialect = dialects.Scala3
    val tree                      = code.parse[Source].get
    NamedFunctionTypeParamsOps.collect(tree, config).length
  }

  test("arity-1 function type is not linted") {
    val code =
      """object O {
        |  val f: Int => String = ???
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("arity-2 function type without names is linted") {
    val code =
      """object O {
        |  val f: (Int, String) => Boolean = ???
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }

  test("arity-2 function type with names is not linted") {
    val code =
      """object O {
        |  val f: (a: Int, b: String) => Boolean = ???
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 0)
  }

  test("context function type without names is linted") {
    val code =
      """object O {
        |  val f: (Int, String) ?=> Boolean = ???
        |}
        |""".stripMargin
    assertEquals(lintCount(code), 1)
  }
}
