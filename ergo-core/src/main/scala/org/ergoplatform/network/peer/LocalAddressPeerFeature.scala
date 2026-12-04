package org.ergoplatform.network.peer

import org.ergoplatform.network.PeerFeature

import java.net.{InetAddress, InetSocketAddress}
import org.ergoplatform.settings.PeerFeatureDescriptors
import org.ergoplatform.serialization.ErgoSerializer
import scorex.util.serialization._
import scorex.util.Extensions._

/**
  * Peer feature required for handling connections from/to local or loopback address
  * @param address local or loopback address
  */
case class LocalAddressPeerFeature(address: InetSocketAddress) extends PeerFeature {
  override type M = LocalAddressPeerFeature
  override val featureId: PeerFeature.Id = PeerFeatureDescriptors.LocalAddressPeerFeatureId

  override def serializer: LocalAddressPeerFeatureSerializer.type = LocalAddressPeerFeatureSerializer
}

object LocalAddressPeerFeatureSerializer extends ErgoSerializer[LocalAddressPeerFeature] {

  private val IPv4AddressLength = 4
  private val IPv6AddressLength = 16
  private val MinPortLength = 1
  private val MaxPortLength = 3

  override def serialize(obj: LocalAddressPeerFeature, w: Writer): Unit = {
    w.putBytes(obj.address.getAddress.getAddress)
    w.putUInt(obj.address.getPort.toLong)
  }

  override def parse(r: Reader): LocalAddressPeerFeature = {
    val remaining = r.remaining
    val addressLength =
      if (remaining >= IPv4AddressLength + MinPortLength && remaining <= IPv4AddressLength + MaxPortLength) {
        IPv4AddressLength
      } else if (remaining >= IPv6AddressLength + MinPortLength && remaining <= IPv6AddressLength + MaxPortLength) {
        IPv6AddressLength
      } else {
        throw new IllegalArgumentException(s"Invalid LocalAddressPeerFeature length: $remaining")
      }
    val fa = r.getBytes(addressLength)
    val port = r.getUInt().toIntExact
    require(r.remaining == 0, s"Unexpected trailing bytes in LocalAddressPeerFeature: ${r.remaining}")
    LocalAddressPeerFeature(new InetSocketAddress(InetAddress.getByAddress(fa), port))
  }
}
