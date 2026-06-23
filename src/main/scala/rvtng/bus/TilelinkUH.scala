package rvtng.bus

import freechips.rocketchip.tilelink._

object TLUH
{
  def apply(addressBits: Int, dataBits: Int, sourceBits: Int, sinkBits: Int, sizeBits: Int) = {
    val params = TLBundleParameters(
      addressBits = addressBits, dataBits = dataBits, sourceBits = sourceBits, sinkBits = sinkBits, sizeBits = sizeBits,
      echoFields = Nil, requestFields = Nil, responseFields = Nil, hasBCE = false)
    new TLBundle(params)
  }
}