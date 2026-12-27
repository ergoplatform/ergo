package org.ergoplatform.network

import org.ergoplatform.network.peer.LocalAddressPeerFeature
import org.ergoplatform.utils.ErgoCorePropertyTest
import scorex.util.ByteArrayBuilder
import scorex.util.serialization.{VLQByteBufferReader, VLQByteBufferWriter}

import java.net.InetSocketAddress
import java.nio.ByteBuffer

class PeerSpecSerializerSpec extends ErgoCorePropertyTest {
  import org.ergoplatform.utils.generators.CoreObjectGenerators._

  property("All variants of peer spec should be serialized and deserialized successfully") {
    forAll(peerSpecGen) { peerSpec =>
      val writer = new VLQByteBufferWriter(new ByteArrayBuilder())
      PeerSpecSerializer.serialize(peerSpec, writer)
      val reader = new VLQByteBufferReader(ByteBuffer.wrap(writer.result().toBytes))
      val actualPeerSpec = PeerSpecSerializer.parse(reader)
      peerSpec shouldBe actualPeerSpec
    }
  }

  property("IPv4 and IPv6 local addresses should be the same after deserialization") {
    val peerSpec = peerSpecGen.sample.get
    for (host <- Seq("127.0.0.1", "192.168.1.10", "::1", "fec0::1:2"); port <- Seq(0, 127, 9030, 65535)) {
      val address = new InetSocketAddress(host, port)
      val bytes = PeerSpecSerializer.toBytes(peerSpec.copy(features = Seq(LocalAddressPeerFeature(address))))
      PeerSpecSerializer.parseBytes(bytes).localAddressOpt shouldBe Some(address)
    }
  }
}
