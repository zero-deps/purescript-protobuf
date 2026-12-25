"use strict"

import { readFileSync } from "node:fs"
import { createFileRegistry, fromBinary, getOption, ScalarType } from "@bufbuild/protobuf"
import { Edition, FeatureSet_FieldPresence, FileDescriptorSetSchema } from "@bufbuild/protobuf/wkt"

export function readSchema(descriptorPath, fileName, omittableName) {
  const files = fromBinary(FileDescriptorSetSchema, readFileSync(descriptorPath))
  const registry = createFileRegistry(files)
  const schema = registry.getFile(fileName)
  if (!schema) throw new Error("Missing file in descriptor set: " + fileName)
  const omittable = omittableName && registry.getExtension(omittableName)
  if (omittableName && (omittable?.extendee.typeName !== "google.protobuf.FieldOptions" ||
      omittable.fieldKind !== "scalar" || omittable.scalar !== ScalarType.BOOL))
    throw new Error("Expected a boolean field option: " + omittableName)
  return { schema, omittable }
}

const scalars = new Map([
  [ScalarType.STRING, ["String", "string"]],
  [ScalarType.BYTES, ["Uint8Array", "byteString"]],
  [ScalarType.BOOL, ["Boolean", "boolean"]],
  [ScalarType.INT32, ["Int", "int32"]],
  [ScalarType.DOUBLE, ["Number", "double"]],
  [ScalarType.UINT32, ["Number", "uint32"]],
  [ScalarType.INT64, ["Number", "int64"]],
])
const upper = s => s[0].toUpperCase() + s.slice(1)

// Emit only imports referenced by this file so small schemas also compile in strict mode.
export function generate(schema, { moduleName, omittable, service, banner }) {
  if (schema.edition !== Edition.EDITION_2026) throw new Error("Expected Edition 2026")
  if (!moduleName) throw new Error("Expected a PureScript module name")
  const lines = []
  const imports = new Map()
  function use(module, ...names) {
    if (!imports.has(module)) imports.set(module, new Set())
    for (const name of names) imports.get(module).add(name)
  }
  function name(m) {
    if (m.file !== schema) throw new Error("Unsupported imported type " + m.typeName)
    return m.parent ? name(m.parent) + m.name : m.name
  }

  function enumeration(e) {
    const type = name(e)
    const values = e.values.filter(v => v.number !== 0).map(v => ({
      ctor: type + v.localName.split("_").filter(Boolean).map(w => upper(w.toLowerCase())).join(""),
      number: v.number,
    }))
    if (!values.length) throw new Error("Expected a nonzero value in " + e)
    use("Prelude", "class Eq", "class Ord")
    use("Proto.Message", "Encoder", "enumeration")
    lines.push("data " + type + " = " + values.map(v => v.ctor).join(" | "),
      "derive instance Eq " + type, "derive instance Ord " + type, "",
      "enum" + type + " :: Encoder " + type + " ()",
      "enum" + type + " = enumeration",
      "  [ " + values.map(v => "{ number: " + v.number + ", value: " + v.ctor + " }").join("\n  , ") + "\n  ]", "")
  }

  function codec(f) {
    if (f.delimitedEncoding) throw new Error("Unsupported delimited field " + f)
    if (f.message?.typeName === "google.protobuf.Timestamp") {
      use("Proto.Message", "timestamp")
      return ["String", "timestamp"]
    }
    if (f.message) return [name(f.message), "msg" + name(f.message)]
    if (f.enum) return [name(f.enum), "enum" + name(f.enum)]
    if (!scalars.has(f.scalar)) throw new Error("Unsupported field " + f)
    if (f.scalar === ScalarType.BYTES) use("Proto.Uint8Array", "Uint8Array")
    const pair = scalars.get(f.scalar)
    use("Proto.Message", pair[1])
    return pair
  }

  function field(f) {
    if (f.kind === "oneof") {
      use("Prelude", "class Eq")
      use("Proto.Message", "alternative", "choice")
      use("Data.Nullable", "notNull")
      const type = name(f.parent) + upper(f.localName)
      const fallback = f.fields.length > 1 ? "\n        _ -> null" : ""
      if (fallback) use("Data.Nullable", "null")
      const cases = f.fields.map(member => {
        const [arg, c] = codec(member)
        const ctor = name(f.parent) + upper(member.localName)
        return { data: ctor + " " + arg, wire: "alternative " + JSON.stringify(member.name) + " " + member.number + " " + c + " " + ctor +
          " (case _ of\n        " + ctor + " value -> notNull value" + fallback + ")" }
      })
      lines.push("data " + type + "\n  = " + cases.map(c => c.data).join("\n  | "), "")
      lines.push("derive instance Eq " + type, "")
      return [type, "choice\n      [ " + cases.map(c => c.wire).join("\n      , ") + "\n      ]"]
    }
    if (f.fieldKind === "map") {
      if (f.mapKey !== ScalarType.STRING) throw new Error("Unsupported map " + f)
      use("Foreign.Object", "Object")
      if (f.scalar === ScalarType.DOUBLE) {
        use("Proto.Message", "dictionaryWith", "double")
        return ["Object Number", "dictionaryWith " + f.number + " double 0.0"]
      }
      if (f.scalar !== ScalarType.STRING) throw new Error("Unsupported map " + f)
      use("Proto.Message", "dictionary")
      return ["Object String", "dictionary " + f.number]
    }
    const [type, c] = codec(f)
    if (f.fieldKind === "list") {
      if (f.packed) throw new Error("Unsupported packed field " + f)
      use("Proto.Message", "repeated")
      return ["Array " + type, "repeated " + f.number + " " + c]
    }
    if (f.presence !== FeatureSet_FieldPresence.EXPLICIT) throw new Error("Expected explicit presence " + f)
    if (omittable && getOption(f, omittable)) {
      use("Data.Nullable", "Nullable")
      use("Proto.Message", "optional")
      return ["Nullable " + type, "optional " + f.number + " " + c]
    }
    use("Proto.Message", "required")
    return [type, "required " + f.number + " " + c]
  }

  function message(msg) {
    msg.nestedEnums.forEach(enumeration)
    msg.nestedMessages.forEach(message)
    use("Proto.Message", "Message", "message")
    const fields = msg.members.map(f => {
      const [type, wire] = field(f)
      return { name: f.localName, prop: f.localName + " :: " + type,
        wire: "field " + JSON.stringify(f.name) + " _." + f.localName + " (" + wire + ")" }
    })
    if (fields.length) {
      use("Proto.Message", "field")
      use("Prelude", "($)", "(<$>)")
      if (fields.length > 1) use("Prelude", "(<*>)")
    } else use("Prelude", "pure")
    const names = fields.map(f => f.name)
    const record = fields.length ? "\n  { " + fields.map(f => f.prop).join("\n  , ") + "\n  }" : " {}"
    const constructor = "(\\" + names.join(" ") + " -> { " + names.join(", ") + " })"
    const codec = fields.length ? " $\n  " + constructor + "\n    <$> " + fields.map(f => f.wire).join("\n    <*> ") : " (pure {})"
    lines.push("type " + name(msg) + " =" + record, "",
      "msg" + name(msg) + " :: Message " + name(msg),
      "msg" + name(msg) + " = message" + codec, "")
  }

  schema.enums.forEach(enumeration)
  schema.messages.forEach(message)
  service?.(schema, { use, name, lines })
  const header = [banner ?? "-- Generated from " + schema.proto.name + ".", "module " + moduleName + " where", ""]
  for (const [module, names] of imports)
    header.push("import " + module + " (" + [...names].sort().join(", ") + ")")
  return [...header, "", ...lines].join("\n")
}
