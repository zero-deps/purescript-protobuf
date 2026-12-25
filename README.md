# purescript-protobuf

Binary Protocol Buffers for PureScript. Use `Proto.Message` to define a typed message once for both encoding and decoding. `Proto.Encode` and `Proto.Decode` provide the lower-level wire primitives.

## Install from GitHub

Add `protobuf` to your dependencies in `spago.yaml`. Replace the example ref with a full commit SHA.

```yaml
package:
  dependencies:
    - protobuf
workspace:
  extraPackages:
    protobuf:
      git: https://github.com/zero-deps/purescript-protobuf.git
      ref: <commit-sha>
```

## Define a message

```purescript
import Prelude
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Proto.Message (Message, boolean, field, message, optional, required, string)

type Page = { title :: String, published :: Nullable Boolean }

page :: Message Page
page = message $
  (\title published -> { title, published })
    <$> field "title" _.title (required 1 string)
    <*> field "published" _.published (optional 2 boolean)

roundTrip :: Page -> Maybe Page
roundTrip input = toMaybe (page.encode input) >>= toMaybe <<< page.decode
```

`encode` and `decode` on a message return nullable results. The separate `Proto.Message.encode` function raises an error in a `MonadThrow Error` context. `page.invalidPath bytes` identifies a failing field, including nested field names and repeated indices. It returns an empty string when no field can be identified or decoding succeeds.

The message decoder rejects unknown fields and requires exactly one case for a `choice`. Optional fields distinguish absent values from explicit defaults. `int64` decodes only integers within JavaScript's safe range. For the full signed 64-bit range use the low-level `bigInt` functions.

`timestamp` represents `google.protobuf.Timestamp` as a string with an explicit UTC offset and decodes to UTC at millisecond precision. `byteString` uses `Proto.Uint8Array` directly. For text-only boundaries, `Proto.Base64` supports the standard alphabet with or without padding.

## Generate messages

Compile an Edition 2026 file with `protoc` 37 or later and include imports in the binary descriptor set.

```sh
protoc -Icodegen --include_imports --descriptor_set_out=example.pb example.proto
```

Use the generator from Bun with `@bufbuild/protobuf` installed in your project. For a Spago Git dependency, import the generator from the checked-out package directory in `.spago/p/protobuf/<commit-sha>/`.

```js
import { generate, readSchema } from "./codegen/index.mjs"

const { schema, omittable } = readSchema("example.pb", "example.proto", "example.may_omit")
const source = generate(schema, { moduleName: "Test.Generated", omittable })
```

See [the example schema](codegen/example.proto) and [its generated types and codecs](test/Generated.purs). Fields have explicit presence. Singular fields are required unless marked with the supplied boolean field option. Omit the third argument to require every singular field. Enum value zero is reserved for unspecified values and the decoder rejects it.

The generator handles nonrecursive messages and enums in one file, oneofs, unpacked repeated fields, string-keyed maps of strings or doubles, double, timestamps, strings, bytes, booleans, int32, uint32 and int64. A `service` callback can add RPC bindings to the same module.

## Build and test

With PureScript 0.15.17, Spago 1.0.6, Bun 1.5.0 and protoc 37 or later on your PATH, run

```sh
bun install --frozen-lockfile
make test
```
