# 4. 生成される API の形

本章は API 案である。名前やシグネチャの確定は未決事項の判断後とする。
コード例は説明のための擬似コードであり、実装ではない。

## 4.1 ロケールごとのモジュール

利用者はロケールごとにモジュールを用意し、生成スプライスを置く。

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.En where

$(haraglideLocale "messages" "en" "en")
--                    ^dir       ^locale ^base locale
```

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.Ja where

$(haraglideLocale "messages" "ja" "en")
```

- 生成されるのは、そのロケールのメッセージ関数だけである。
  他ロケールの文言は含まれない。
- 検証は生成時に行われる。日本語モジュールをビルドする時点で、
  英語ベースに対する欠落等がエラーになる。
- JSON ファイルへの依存が登録され、定義を変更すれば再生成される。
  生成コードをファイルとしてコミットすることはない。

## 4.2 メッセージ関数

名前空間のパスを camelCase 化した関数名になる。

```haskell
-- Messages.En
appTitle       :: Text
greeting       :: Text -> Text          -- name
inbox          :: Int -> Text           -- count（複数形で分岐）
accountBalance :: Int -> Text -> Text   -- amount, currency
status         :: Text -> Text          -- state（select で分岐）
```

- 引数の型・個数・順序は `$params` の宣言から決まる。
  型違い・不足・余分は通常の型エラーになる。
- 関数は純粋であり、ロケール引数を持たない（モジュール自体が
  ロケールを表す）。暗黙の解決やグローバル状態は無い。
- パラメータの描画は型クラス経由とする。組み込み型には
  インスタンスを提供し、利用者型はインスタンス追加で対応する。

## 4.3 セグメント版

各メッセージについて、構造化セグメント列を返す版も生成する。

```haskell
greetingSegments :: Text -> [Segment]
-- greetingSegments "yu"
--   == [TextSegment "Hello, ", PlaceholderSegment "name" "yu", TextSegment "!"]
```

- `Segment` はテキスト断片と、プレースホルダ名・描画済み値の組。
- プレーンテキスト版はセグメント列の描画として定義できる。
- リンク化・強調・属性付け等のリッチな描画は、セグメント列を
  受け取る呼び出し側が行う。ハラグライドは描画方法を決めない。
- プレースホルダ値を描画済みテキストではなく元の型のまま保持する
  形（存在型等）は、複雑さとの兼ね合いで未決事項 Q-08 とする。

## 4.4 ディスパッチャ（任意）

ロケール値で分岐する関数群が欲しい場合だけ、別モジュールで生成する。

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.Dispatch where

$(haraglideDispatcher "messages" "en" ["en", "ja"])
```

```haskell
greeting :: Locale -> Text -> Text
inbox    :: Locale -> Int -> Text
```

- ディスパッチャは全ロケールの文言を含む。import した場合だけ
  バイナリに入る。
- 未知のロケールに対する扱い（ベースロケールへ落とす等）は
  仕様として明記する。暗黙のフォールバックと誤解されないよう、
  ドキュメントと型で区別する（未決事項 Q-09）。

## 4.5 ロケール解決

ロケール決定は純粋関数として提供し、外殻で一度だけ使う。

```haskell
data LocalePreference = LocalePreference
    { preferredExplicit    :: Maybe Locale  -- 明示設定
    , preferredEnvironment :: [Locale]      -- 環境由来の候補（優先順）
    , preferredFallback    :: Locale        -- 最終的な既定値
    }

resolveLocale :: [Locale] -> LocalePreference -> Locale
--             ^利用可能ロケール
```

- 候補は明示設定、環境候補の順に試す。
- 完全一致を優先し、次に言語部分の一致（`ja-JP` に対して `ja`）を
  許す。
- どれも合わなければ既定値を返す。全域関数とする。
- Accept-Language 形式の文字列を候補リストへ変換する純粋関数も
  提供する。環境変数やヘッダの取得自体は呼び出し側の責務。

## 4.6 動的アクセス（別経路）

コンパイル時にキーが定まらない場合のための、明示的に分離した経路。

```haskell
lookupMessage :: Catalog -> MessageKey -> [(Text, Text)] -> Maybe Text
```

- 存在しないキー、不足パラメータは `Nothing`。
- 通常のメッセージ関数とは混ぜない。利用箇所が型から分かるようにし、
  「型安全でない経路を使っている」ことがコードレビューで見える形にする。

## 4.7 エラーメッセージ

生成時エラーは、翻訳者と開発者の双方が直せる形を目指す。

- どのファイルの、どのキーの、何が問題かを示す。
- 期待される形（必要な複数形カテゴリ、宣言済みパラメータ等）を
  併記する。
- 検出できた問題をまとめて報告し、一つ直すたびに再ビルドを
  強要しない。
- エラー文言自体の言語（英語のみか、日本語併記か）は未決事項 Q-10。
