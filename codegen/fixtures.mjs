"use strict"

import { ScalarType } from "@bufbuild/protobuf"

// Generate Protobuf-ES inputs for the scalar and message types supported by generate().
export function fixture(schema, variant = 0) {
  if (schema.typeName === "google.protobuf.Timestamp") return { seconds: 1787654321n, nanos: 123000000 }
  function value(f) {
    if (f.message) return fixture(f.message, variant)
    if (f.enum) {
      const values = f.enum.values.filter(v => v.number !== 0)
      return values[variant % values.length].number
    }
    return {
      [ScalarType.STRING]: "Привіт 🌍 " + f.localName,
      [ScalarType.BYTES]: Uint8Array.of(0, 128, 255),
      [ScalarType.INT64]: BigInt(Number.MAX_SAFE_INTEGER),
      [ScalarType.DOUBLE]: -123.45,
      [ScalarType.INT32]: -120,
      [ScalarType.UINT32]: 4294967295,
      [ScalarType.BOOL]: false,
    }[f.scalar]
  }
  return Object.fromEntries(schema.members.map(f => {
    if (f.kind === "oneof") {
      const member = f.fields[variant % f.fields.length]
      return [f.localName, { case: member.localName, value: value(member) }]
    }
    if (f.fieldKind === "map") return [f.localName, f.scalar === ScalarType.DOUBLE ? { first: 0, second: 42.03 } : { first: "1", second: "2" }]
    return [f.localName, f.fieldKind === "list" ? [value(f), value(f)] : value(f)]
  }))
}

// Strip descriptor metadata and convert wire scalars to the generated representation.
export function plain(value) {
  if (value?.$typeName === "google.protobuf.Timestamp")
    return new Date(Number(value.seconds) * 1000 + value.nanos / 1e6).toISOString()
  if (typeof value === "bigint") {
    if (!Number.isSafeInteger(Number(value))) throw new RangeError("Integer exceeds safe range")
    return Number(value)
  }
  if (value instanceof Uint8Array) return value
  if (Array.isArray(value)) return value.map(plain)
  if (value && typeof value === "object") {
    return Object.fromEntries(Object.entries(value).filter(([key]) => key !== "$typeName")
      .map(([key, v]) => [key, plain(v)]))
  }
  return value
}
