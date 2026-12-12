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
- Security hardening from a pre-release review: duplicate keys
  rejected inside `$params` and plural/select forms, `$fallback`
  rejected in the base locale, `custom:` types must be qualified
  type names, locale file names restricted to a locale-tag shape
  (no path separators, drive-relative names, or Windows device
  names), control characters escaped and error lists capped in
  build output, generated binders hygienic against parameter-name
  collisions, and dynamic parameter parsing strict and bounded
  (no integer overflow wrap, no non-finite doubles).
