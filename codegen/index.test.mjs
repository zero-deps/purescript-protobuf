"use strict"

import assert from "node:assert/strict"
import { execFileSync } from "node:child_process"
import { readFileSync, unlinkSync } from "node:fs"
import test from "node:test"
import { create, fromBinary, toBinary } from "@bufbuild/protobuf"
import { msgReply } from "../output/Test.Generated/index.js"
import { fixture, plain } from "./fixtures.mjs"
import { generate, readSchema } from "./index.mjs"

const descriptor = "output/example-" + process.pid + ".pb"
execFileSync("protoc", ["-Icodegen", "--include_imports", "--descriptor_set_out=" + descriptor, "example.proto"])
const { schema, omittable } = readSchema(descriptor, "example.proto", "example.may_omit")
unlinkSync(descriptor)

test("a descriptor generates the compiled module using a custom field option", () => {
  const source = generate(schema, { moduleName: "Test.Generated", omittable })
  assert.equal(source, readFileSync("test/Generated.purs", "utf8"))
  const required = generate(schema, { moduleName: "Example" })
  assert.match(required, /required 2 int64/)
  assert.doesNotMatch(required, /optional/)
})

test("both alternatives round trip with Protobuf-ES and maintain explicit presence", () => {
  const reply = schema.messages[0]
  for (const variant of [0, 1]) {
    const input = create(reply, fixture(reply, variant))
    const value = msgReply.decode(toBinary(reply, input))
    assert.equal(value.sequence, Number.MAX_SAFE_INTEGER)
    assert.deepEqual(fromBinary(reply, msgReply.encode(value)), input)
    assert.equal(plain(input).sequence, value.sequence)
  }
  const input = create(reply, fixture(reply))
  input.sequence = undefined
  assert.equal(msgReply.decode(toBinary(reply, input)).sequence, null)
  input.status = 0
  assert.equal(msgReply.decode(toBinary(reply, input)), null)
  assert.throws(() => plain(9007199254740992n), RangeError)
})

test("double fields and numeric maps preserve IEEE values and reject truncated data", () => {
  const reply = schema.messages[0]
  for (const amount of [0, -0, 0.29, -123.45, 1024 - 2 ** -43, Number.MIN_VALUE, Number.MAX_VALUE, Infinity, -Infinity, NaN]) {
    const input = create(reply, { ...fixture(reply), amount, rates: { USD: amount } })
    const decoded = msgReply.decode(toBinary(reply, input))
    assert(Object.is(decoded.amount, amount))
    assert(Object.is(decoded.rates.USD, amount))
    const output = fromBinary(reply, msgReply.encode(decoded))
    assert(Object.is(output.amount, amount))
    assert(Object.is(output.rates.USD, amount))
  }
  const bytes = toBinary(reply, create(reply, { ...fixture(reply), rates: {}, names: {} }))
  assert.equal(msgReply.decode(bytes.slice(0, -1)), null)
  const defaults = msgReply.decode(Uint8Array.of(...bytes, 50, 0))
  assert.equal(defaults.rates[""], 0)
})
