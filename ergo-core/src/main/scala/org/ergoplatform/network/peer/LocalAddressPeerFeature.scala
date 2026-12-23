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

  override def serialize(obj: LocalAddressPeerFeature, w: Writer): Unit = {
    w.putBytes(obj.address.getAddress.getAddress)
    w.putUInt(obj.address.getPort.toLong)
  }

  override def parse(r: Reader): LocalAddressPeerFeature = {
    // the address comes without its length, an IPv4 address with a port is always shorter than an IPv6 address
    val addressLength = if (r.remaining > IPv6AddressLength) IPv6AddressLength else IPv4AddressLength
    val fa = r.getBytes(addressLength)
    val port = r.getUInt().toIntExact
    LocalAddressPeerFeature(new InetSocketAddress(InetAddress.getByAddress(fa), port))
  }
}
