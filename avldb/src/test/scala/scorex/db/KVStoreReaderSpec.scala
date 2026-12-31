package scorex.db

import org.iq80.leveldb.DBException
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

class KVStoreReaderSpec extends AnyPropSpec with Matchers {

  property("isDatabaseError finds a database error among causes") {
    val dbError = new DBException("bad block")
    KVStoreReader.isDatabaseError(dbError) shouldBe true
    KVStoreReader.isDatabaseError(new Exception(new RuntimeException("wrapped", dbError))) shouldBe true
  }

  property("isDatabaseError is false for other errors") {
    KVStoreReader.isDatabaseError(new Exception("Box not found")) shouldBe false
    KVStoreReader.isDatabaseError(new Exception("bad block", new NoSuchElementException())) shouldBe false
  }

}
