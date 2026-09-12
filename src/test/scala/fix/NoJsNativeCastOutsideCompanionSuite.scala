package fix

import munit.FunSuite
import scala.meta._
import scala.meta.internal.{semanticdb => sdb}
import scalafix.v1._

final class NoJsNativeCastOutsideCompanionSuite extends FunSuite {

  private val config: NoJsNativeCastOutsideCompanionConfig =
    NoJsNativeCastOutsideCompanionConfig.default.copy(
      severity = "error",
      excludePaths = Nil
    )

  private val jsNativeAnnotation = sdb.AnnotationTree(
    sdb.TypeRef(sdb.NoType, "scala/scalajs/js/native#", Nil),
    Nil
  )

  private val nativeTraitInfo = sdb.SymbolInformation(
    symbol = "pkg/NativePort#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TRAIT,
    properties = 0,
    displayName = "NativePort",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val nativeClassInfo = sdb.SymbolInformation(
    symbol = "pkg/NativeClass#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.CLASS,
    properties = 0,
    displayName = "NativeClass",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val otherNativeTraitInfo = sdb.SymbolInformation(
    symbol = "pkg/OtherPort#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TRAIT,
    properties = 0,
    displayName = "OtherPort",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val nativeObjectInfo = sdb.SymbolInformation(
    symbol = "pkg/NativeSingleton.",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.OBJECT,
    properties = 0,
    displayName = "NativeSingleton",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val nonNativeTraitInfo = sdb.SymbolInformation(
    symbol = "pkg/PlainTrait#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TRAIT,
    properties = 0,
    displayName = "PlainTrait",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = Nil
  )

  private val aliasInfo = sdb.SymbolInformation(
    symbol = "pkg/PortAlias#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TYPE,
    properties = 0,
    displayName = "PortAlias",
    signature = sdb.TypeSignature(None, sdb.NoType, sdb.TypeRef(sdb.NoType, "pkg/NativePort#", Nil)),
    annotations = Nil
  )

  private val optionInfo = sdb.SymbolInformation(
    symbol = "scala/Option#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.CLASS,
    properties = 0,
    displayName = "Option",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = Nil
  )

  private val markerInfo = sdb.SymbolInformation(
    symbol = "pkg/Marker#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TRAIT,
    properties = 0,
    displayName = "Marker",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = Nil
  )

  private val typeParamWithNativeBoundInfo = sdb.SymbolInformation(
    symbol = "pkg/Test.foo().[T]",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TYPE_PARAMETER,
    properties = 0,
    displayName = "T",
    signature = sdb.TypeSignature(None, sdb.NoType, sdb.TypeRef(sdb.NoType, "pkg/NativePort#", Nil)),
    annotations = Nil
  )

  private val jsDynamicInfo = sdb.SymbolInformation(
    symbol = "scala/scalajs/js/Dynamic#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.TRAIT,
    properties = 0,
    displayName = "Dynamic",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val jsPromiseInfo = sdb.SymbolInformation(
    symbol = "scala/scalajs/js/Promise#",
    language = sdb.Language.SCALA,
    kind = sdb.SymbolInformation.Kind.CLASS,
    properties = 0,
    displayName = "Promise",
    signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
    annotations = List(jsNativeAnnotation)
  )

  private val allSymbols = List(
    nativeTraitInfo,
    nativeClassInfo,
    otherNativeTraitInfo,
    nativeObjectInfo,
    nonNativeTraitInfo,
    aliasInfo,
    optionInfo,
    markerInfo,
    typeParamWithNativeBoundInfo,
    jsDynamicInfo,
    jsPromiseInfo
  )

  private def makeOcc(tree: scala.meta.Tree, sym: String): sdb.SymbolOccurrence =
    sdb.SymbolOccurrence(
      Some(sdb.Range(tree.pos.startLine, tree.pos.startColumn, tree.pos.endLine, tree.pos.endColumn)),
      sym,
      sdb.SymbolOccurrence.Role.REFERENCE
    )

  private def makeDefOcc(tree: scala.meta.Tree, sym: String): sdb.SymbolOccurrence =
    sdb.SymbolOccurrence(
      Some(sdb.Range(tree.pos.startLine, tree.pos.startColumn, tree.pos.endLine, tree.pos.endColumn)),
      sym,
      sdb.SymbolOccurrence.Role.DEFINITION
    )

  test("positive: cast to @js.native trait outside companion is linted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[NativePort]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.head
    val occurrences = List(makeOcc(tpe, "pkg/NativePort#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("Unsafe cast to `@js.native` type `NativePort`"))
  }

  test("positive: cast to @js.native class outside companion is linted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[NativeClass]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativeClass" => t }.head
    val occurrences = List(makeOcc(tpe, "pkg/NativeClass#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
  }

  test("positive: cast to dealiased type alias of @js.native trait outside companion is linted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[PortAlias]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "PortAlias" => t }.head
    val occurrences = List(makeOcc(tpe, "pkg/PortAlias#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("Unsafe cast to `@js.native` type `NativePort`"))
  }

  test("positive: cast to renamed import of @js.native trait resolves to target symbol and is linted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[RenamedPort]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "RenamedPort" => t }.head
    // In SemanticDB, renamed import usages resolve directly to the canonical symbol
    val occurrences = List(makeOcc(tpe, "pkg/NativePort#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
  }

  test("negative: cast inside target companion object def is accepted") {
    val code =
      """object NativePort {
        |  def of(): NativePort = js.Dynamic.literal().asInstanceOf[NativePort]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val objDef = parsed.collect { case o: Defn.Object => o }.head
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.last
    val occurrences = List(
      makeDefOcc(objDef.name, "pkg/NativePort."),
      makeOcc(tpe, "pkg/NativePort#")
    )
    val objInfo = sdb.SymbolInformation(
      symbol = "pkg/NativePort.",
      language = sdb.Language.SCALA,
      kind = sdb.SymbolInformation.Kind.OBJECT,
      properties = 0,
      displayName = "NativePort",
      signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
      annotations = Nil
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, objInfo :: allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("negative: cast inside nested private helper method inside target companion is accepted") {
    val code =
      """object NativePort {
        |  private def helper(): NativePort = js.Dynamic.literal().asInstanceOf[NativePort]
        |  def of(): NativePort = helper()
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val objDef = parsed.collect { case o: Defn.Object => o }.head
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.last
    val occurrences = List(
      makeDefOcc(objDef.name, "pkg/NativePort."),
      makeOcc(tpe, "pkg/NativePort#")
    )
    val objInfo = sdb.SymbolInformation(
      symbol = "pkg/NativePort.",
      language = sdb.Language.SCALA,
      kind = sdb.SymbolInformation.Kind.OBJECT,
      properties = 0,
      displayName = "NativePort",
      signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
      annotations = Nil
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, objInfo :: allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("negative: cast inside nested private helper object inside target companion is accepted") {
    val code =
      """object NativePort {
        |  private object InnerHelper {
        |    def make(): NativePort = js.Dynamic.literal().asInstanceOf[NativePort]
        |  }
        |  def of(): NativePort = InnerHelper.make()
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val outerObj = parsed.collect { case o: Defn.Object if o.name.value == "NativePort" => o }.head
    val innerObj = parsed.collect { case o: Defn.Object if o.name.value == "InnerHelper" => o }.head
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.last
    val occurrences = List(
      makeDefOcc(outerObj.name, "pkg/NativePort."),
      makeDefOcc(innerObj.name, "pkg/NativePort.InnerHelper."),
      makeOcc(tpe, "pkg/NativePort#")
    )
    val outerObjInfo = sdb.SymbolInformation(
      symbol = "pkg/NativePort.",
      language = sdb.Language.SCALA,
      kind = sdb.SymbolInformation.Kind.OBJECT,
      properties = 0,
      displayName = "NativePort",
      signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
      annotations = Nil
    )
    val innerObjInfo = sdb.SymbolInformation(
      symbol = "pkg/NativePort.InnerHelper.",
      language = sdb.Language.SCALA,
      kind = sdb.SymbolInformation.Kind.OBJECT,
      properties = 0,
      displayName = "InnerHelper",
      signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
      annotations = Nil
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, outerObjInfo :: innerObjInfo :: allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("positive: cast inside another facade's companion object is linted") {
    val code =
      """object OtherPort {
        |  def of(): NativePort = js.Dynamic.literal().asInstanceOf[NativePort]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val objDef = parsed.collect { case o: Defn.Object => o }.head
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.last
    val occurrences = List(
      makeDefOcc(objDef.name, "pkg/OtherPort."),
      makeOcc(tpe, "pkg/NativePort#")
    )
    val objInfo = sdb.SymbolInformation(
      symbol = "pkg/OtherPort.",
      language = sdb.Language.SCALA,
      kind = sdb.SymbolInformation.Kind.OBJECT,
      properties = 0,
      displayName = "OtherPort",
      signature = sdb.ClassSignature(None, Nil, sdb.NoType, None),
      annotations = Nil
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, objInfo :: allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
  }

  test("edge: compound target NativePort & Marker is rejected") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[NativePort & Marker]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val nativeTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.head
    val markerTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "Marker" => t }.head
    val occurrences = List(
      makeOcc(nativeTpe, "pkg/NativePort#"),
      makeOcc(markerTpe, "pkg/Marker#")
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("compound type"))
  }

  test("edge: compound target NativePort | OtherPort is rejected") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[NativePort | OtherPort]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val nativeTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.head
    val otherTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "OtherPort" => t }.head
    val occurrences = List(
      makeOcc(nativeTpe, "pkg/NativePort#"),
      makeOcc(otherTpe, "pkg/OtherPort#")
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("compound type"))
  }

  test("edge: abstract target with native upper bound [T <: NativePort] is rejected") {
    val code =
      """object Consumer {
        |  def foo[T <: NativePort](x: Any): T = x.asInstanceOf[T]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val castT = parsed.collect { case t: scala.meta.Type.Name if t.value == "T" => t }.last
    val occurrences = List(makeOcc(castT, "pkg/Test.foo().[T]"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("abstract type parameter"))
  }

  test("edge: native singleton object target is rejected") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[NativeSingleton]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativeSingleton" => t }.head
    val occurrences = List(makeOcc(tpe, "pkg/NativeSingleton."))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 1)
    assert(diagnostics.head.message.contains("singleton object"))
  }

  test("negative: Option[NativePort] is outside the rule and accepted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[Option[NativePort]]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val optTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "Option" => t }.head
    val nativeTpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "NativePort" => t }.head
    val occurrences = List(
      makeOcc(optTpe, "scala/Option#"),
      makeOcc(nativeTpe, "pkg/NativePort#")
    )
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("negative: non-native type cast is accepted") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[PlainTrait]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "PlainTrait" => t }.head
    val occurrences = List(makeOcc(tpe, "pkg/PlainTrait#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("negative: framework-native js.Dynamic cast is accepted per escape hatch") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[Dynamic]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "Dynamic" => t }.head
    val occurrences = List(makeOcc(tpe, "scala/scalajs/js/Dynamic#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }

  test("negative: framework-native js.Promise cast is accepted per escape hatch") {
    val code =
      """object Consumer {
        |  def run(x: Any): Any = x.asInstanceOf[Promise[String]]
        |}""".stripMargin
    implicit val dialect: Dialect = dialects.Scala3
    val parsed = code.parse[Source].get
    val tpe = parsed.collect { case t: scala.meta.Type.Name if t.value == "Promise" => t }.head
    val occurrences = List(makeOcc(tpe, "scala/scalajs/js/Promise#"))
    implicit val doc: SemanticDocument = SemanticDocBridge.makeDoc(code, allSymbols, occurrences)

    val diagnostics = NoJsNativeCastOutsideCompanionOps.collect(doc, config)
    assertEquals(diagnostics.length, 0)
  }
}
