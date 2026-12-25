"use strict"

export const splitFloat64 = value => {
  const view = new DataView(new ArrayBuffer(8))
  view.setFloat64(0, value, true)
  return { low: view.getInt32(0, true), high: view.getInt32(4, true) }
}

export const writeSplitVarint64 = lowBits => highBits => {
  var buffer_ = []
  // Break the binary representation into chunks of 7 bits, set the 8th bit
  // in each chunk if it's not the final chunk, and append to the result.
  while (highBits > 0 || lowBits > 127) {
    buffer_.push((lowBits & 0x7f) | 0x80)
    lowBits = ((lowBits >>> 7) | (highBits << 25)) >>> 0
    highBits = highBits >>> 7
  }
  buffer_.push(lowBits)
  return buffer_
}

export const splitInt64 = value => {
  var TWO_TO_32 = 4294967296
  // Convert to sign-magnitude representation.
  var sign = (value < 0)
  value = Math.abs(value)

  // Extract low 32 bits and high 32 bits as unsigned integers.
  var lowBits = value >>> 0
  var highBits = Math.floor((value - lowBits) /
                            TWO_TO_32)
  highBits = highBits >>> 0

  // Perform two's complement conversion if the sign bit was set.
  if (sign) {
    highBits = ~highBits >>> 0
    lowBits = ~lowBits >>> 0
    lowBits += 1
    if (lowBits > 0xFFFFFFFF) {
      lowBits = 0
      highBits++
      if (highBits > 0xFFFFFFFF) highBits = 0
    }
  }

  return { low: lowBits, high: highBits }
}

export const splitBigInt = value => {
  var TWO_TO_32 = 4294967296n
  // Convert to sign-magnitude representation.
  var sign = (value < 0)
  value = sign ? -value : value

  // Extract low 32 bits and high 32 bits as unsigned integers.
  var lowBits = BigInt.asUintN(32, value)
  var highBits = Math.floor(Number((value - lowBits) / TWO_TO_32))
  highBits = highBits >>> 0

  lowBits = Number(lowBits)

  // Perform two's complement conversion if the sign bit was set.
  if (sign) {
    highBits = ~highBits >>> 0
    lowBits = ~lowBits >>> 0
    lowBits += 1
    if (lowBits > 0xFFFFFFFF) {
      lowBits = 0
      highBits++
      if (highBits > 0xFFFFFFFF) highBits = 0
    }
  }

  return { low: lowBits, high: highBits }
}