# haraglide

Compile-time typed i18n messages from JSON, without committed
generated code.

Haraglide turns per-locale JSON message definitions into typed
Haskell message functions at compile time via Template Haskell.
Translators only touch JSON; developers only call functions.

- **No generated source in your repository.** Generation happens in a
  splice; JSON files are registered as build dependencies.
- **Missing translations are compile errors**, not runtime fallbacks.
  Untranslated messages must be declared with `$fallback`.
- **Locales are explicit values**, resolved once by the caller.
  Message functions are pure; there is no global locale state and no
  per-call locale resolution.
- **One module per locale.** Unused locales never reach the binary.
  An optional dispatcher module branches on a `Locale` value.
- **Translator notes** (`$comment` / `$context`) live in the JSON
  and never reach generated code.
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

See the `example/` directory in the source distribution for a
runnable version (`cabal run haraglide-example`), and the Haddock
documentation of `Haraglide.TH` for the full message format and
settings.

## Performance

Translation must not be slow, at compile time or at runtime.

- The JSON parser is a single pass over a strict `ByteString`,
  specialized for message definitions. Strings without escapes are
  zero-copy slices, and cross-locale validation is one merge over
  two maps. Nothing is quadratic in catalog size.
- Generated functions contain no dictionary lookup and no locale
  resolution: literal fragments and rendered parameters are combined
  with a single `Text.concat`.
- For very large catalogs, shard generation across modules by
  namespace with `settingsNamespace`. Each sharded module parses
  only its own namespace subtree; sibling namespaces are skipped by
  byte scanning. Segments and the dynamic catalog roughly triple
  generated code size, so disable them
  (`settingsGenerateSegments = False`,
  `settingsGenerateCatalog = False`) where they are not needed.

Measured on a synthetic 50,000-message catalog (two locales,
5.3 MB of JSON per locale) on a throttled CI-class CPU; run
`cabal bench` to reproduce: JSON parse ~150 ms, full catalog parse
with cross-locale validation ~0.7 s, rendering a message with two
parameters ~0.2 µs, locale resolution ~3 ns (once, not per message).

## Status

0.1.0.0, initial release. Built-in plural tables cover English and
Japanese; other locales can supply categories and a rule function
through settings.

## Security model

Message definitions are trusted build input, in the same sense as
source code: the splice reads them at compile time (following
symlinks, like any file the build reads) and the message text
becomes part of the compiled program. Do not build catalogs from
untrusted sources. Within that model, haraglide still treats the
contents defensively:

- Catalog strings never become code. Message text, select keys,
  and key paths are emitted as string literals; keys and parameter
  names are validated as identifiers; `custom:` parameter types
  must be qualified type names and refer to types the developer
  has in scope, as does `settingsPluralRuleFunction`.
- A locale name becomes a file name, so it is restricted to a
  locale-tag shape; path separators, drive-relative names, and
  Windows device names are rejected. `settingsDirectory` is the
  developer's choice and may point anywhere.
- Translator notes (`$comment` / `$context`) are parsed and then
  discarded; they never reach generated code.
- Errors escape control characters from catalog-derived strings
  and are capped, so a bad catalog cannot inject terminal escapes
  or flood build logs.
- Duplicate keys are rejected everywhere, including inside
  `$params` and plural/select forms, so a catalog cannot mean two
  things to two parsers.
- Namespace-sharded generation validates the selected namespace;
  sibling subtrees are skipped by scanning (duplicate keys on the
  path are still reported). Validate the whole catalog in CI if
  sibling content must be checked too.
- There is no hard catalog-size cap: generated code is
  proportional to catalog size, as with source code. The parser
  itself is single-pass with a nesting-depth cap, and validation
  is linearithmic.
- The dynamic catalog parses parameter values strictly and with
  bounds (no integer overflow wrap, no non-finite doubles,
  absurdly long numerals rejected), since those values may be
  untrusted runtime input.

## Inspiration

Haraglide is inspired by, and named in homage to,
[Paraglide JS](https://paraglidejs.com/en), the compiler-first i18n
library for JavaScript. The core idea — translators edit JSON,
developers call typed message functions — comes from there;
haraglide rethinks the architecture for Haskell and Template
Haskell. Respect to the Paraglide and inlang teams.

## License

BSD-3-Clause.
