# haraglide

Compile-time typed i18n messages from JSON, without committed
generated code.

Haraglide turns per-locale JSON message definitions into typed
Haskell message functions at compile time via Template Haskell:

- **No generated source in your repository.** Generation happens in a
  splice; JSON files are registered as build dependencies.
- **Missing translations are compile errors**, not runtime fallbacks.
  Untranslated messages must be declared with `$fallback`.
- **Locales are explicit values**, resolved once by the caller.
  Message functions are pure; there is no global locale state and no
  per-call locale resolution.
- **One module per locale.** Unused locales never reach the binary.
  An optional dispatcher module branches on a `Locale` value.
- **Translators only touch JSON**, including `$comment` / `$context`
  notes that never reach generated code.
- **Structured plural and select forms**, validated against each
  locale's CLDR categories. A target locale may need more plural
  forms than the base locale; that is accepted, and missing forms
  are compile errors.
- **Segment versions** of every message return structured pieces, so
  callers can render links or emphasis around placeholders.

## Example

`messages/en.json`:

```json
{
  "greeting": {
    "$comment": "Shown on the home screen.",
    "$params": { "name": "Text" },
    "text": "Hello, {name}!"
  },
  "inbox": {
    "$params": { "count": "Int" },
    "plural": {
      "param": "count",
      "forms": { "one": "{count} message", "other": "{count} messages" }
    }
  }
}
```

`messages/ja.json`:

```json
{
  "greeting": { "text": "こんにちは、{name}さん！" },
  "inbox": {
    "plural": { "param": "count", "forms": { "other": "{count} 件のメッセージ" } }
  }
}
```

One module per locale:

```haskell
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.En where

import Haraglide.TH

$(haraglideLocale defaultSettings
    { settingsDirectory = "messages"
    , settingsLocale = "en"
    , settingsBaseLocale = "en"
    })
```

Then call the generated functions:

```haskell
greeting "yu"  -- "Hello, yu!"
inbox 1        -- "1 message"
inbox 5        -- "5 messages"
greetingSegments "yu"
-- [TextSegment "Hello, ", PlaceholderSegment "name" "yu", TextSegment "!"]
```

Parameter types are checked by GHC: wrong types, missing arguments,
and extra arguments are ordinary type errors. Argument order is the
dictionary order of parameter names.

See `example/` for a runnable version (`cabal run haraglide-example`)
and `docs/` for the full requirements and message-format
specification.

## Performance

Translation must not be slow, at compile time or at runtime.

- The JSON parser is a single pass over a strict `ByteString`,
  specialized for message definitions. Strings without escapes are
  zero-copy slices; objects stay association lists instead of building
  a `Map` per object. Cross-locale validation is one merge over two
  maps. Nothing is quadratic in catalog size.
- Generated functions contain no dictionary lookup and no locale
  resolution: literal fragments and rendered parameters are combined
  with a single `Text.concat`.
- For very large catalogs, shard generation across modules by
  namespace with `settingsNamespace`, so no single module carries
  tens of thousands of declarations.

Measured on a synthetic 50,000-message catalog (two locales,
5.3 MB of JSON per locale) on a throttled CI-class CPU; run
`cabal bench` to reproduce:

- JSON parse: ~150 ms; full catalog parse with validation of one
  locale against the base: ~0.7 s; cross-locale validation alone:
  ~70 ms.
- Rendering a message with two parameters: ~0.2 µs.
- Locale resolution: ~3 ns, and it happens once, not per message.

Generating 50,000 messages sharded into 50 namespace modules
compiles in about 4 minutes on the same CPU with
`settingsGenerateSegments = False` and
`settingsGenerateCatalog = False`. Segments and the dynamic catalog
roughly triple generated code size, so for very large catalogs
disable them where they are not needed, or shard into smaller
namespaces. Each sharded module parses only its own namespace
subtree; sibling namespaces are skipped by byte scanning.

## Status

0.1.0.0, initial release. Built-in plural tables cover English and
Japanese; other locales can supply categories and a rule function
through settings. See `docs/08-open-questions.md` for scope decisions
and planned extensions.

## License

BSD-3-Clause.
