package scalafix.v1

import scala.meta._
import scala.meta.internal.semanticdb._
import scalafix.internal.v1.InternalSemanticDoc

object SemanticDocBridge {
  def makeDoc(
    text: String,
    symbols: List[SymbolInformation] = Nil,
    occurrences: List[SymbolOccurrence] = Nil,
    customSymtab: Option[scala.meta.internal.symtab.SymbolTable] = None
  ): SemanticDocument = {
    implicit val dialect: Dialect = dialects.Scala3
    val input = Input.VirtualFile("Test.scala", text)
    val sdoc = SyntacticDocument.fromInput(input, dialects.Scala3)
    val textDoc = TextDocument(
      schema = Schema.SEMANTICDB4,
      uri = "Test.scala",
      text = text,
      symbols = symbols,
      occurrences = occurrences
    )
    val symMap = symbols.map(s => s.symbol -> s).toMap
    val symtab = customSymtab.getOrElse {
      new scala.meta.internal.symtab.SymbolTable {
        def info(symbol: String): Option[SymbolInformation] = symMap.get(symbol)
      }
    }
    val internalDoc = new InternalSemanticDoc(sdoc, textDoc, symtab)
    new SemanticDocument(internalDoc)
  }
}
