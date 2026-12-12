# Changelog

## 0.1.0.0

Initial release.

- JSON message definitions per locale, generated into typed message
  functions by Template Haskell. No generated source is committed.
- Text, plural (CLDR categories, English and Japanese built in), and
  select messages; `$comment` / `$context` translator notes;
  explicit `$fallback` declarations for untranslated messages.
- Cross-locale validation at compile time: missing or extra keys,
  undeclared placeholders, parameter mismatches, plural category
  errors, and identifier collisions are reported together with
  file and key path.
- Segment versions of every message, an optional locale dispatcher,
  pure locale resolution, Accept-Language parsing, and a deliberately
  separate dynamic catalog lookup.
- Single-pass JSON parser specialized for message definitions;
  validation is one map merge, so large catalogs stay linearithmic.
