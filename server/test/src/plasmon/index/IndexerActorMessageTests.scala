package plasmon.index

import ch.epfl.scala.bsp4j as b

class IndexerActorMessageTests extends munit.FunSuite {

  import IndexerActor.Message

  test("Index and InterruptIndexing messages interrupt indexing") {
    val index = Message.Index(Map.empty, None, None, None, None, mayReadFromBspCache = false)
    assert(index.interruptsIndexing)
    // used to be missed while indexing, so that an interrupted run reported success
    assert(Message.InterruptIndexing.interruptsIndexing)
  }

  test("other messages don't interrupt indexing") {
    val source = os.temp.dir(prefix = "plasmon-test") / "A.scala"
    val target = new b.BuildTargetIdentifier("file:///target")
    assert(!Message.ExpireSymbolDocDefinitions(source, target, Nil).interruptsIndexing)
    assert(!Message.IndexWorkspaceSourceSymbols(source, None, target, Nil).interruptsIndexing)
  }
}
