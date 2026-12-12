# 4. 生成される API の形

本章は初期版で生成する API の形を定める。
コード例は説明のための擬似コードであり、実装ではない。

## 4.1 ロケールごとのモジュール

利用者はロケールごとにモジュールを用意し、生成スプライスを置く。

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.En where

$(haraglideLocale defaultSettings
    { settingsDirectory = "messages"
    , settingsLocale = "en"
    , settingsBaseLocale = "en"
    })
```

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.Ja where

$(haraglideLocale defaultSettings
    { settingsDirectory = "messages"
    , settingsLocale = "ja"
    , settingsBaseLocale = "en"
    })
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
- プレースホルダ値は描画済みテキストで保持する。元の型のまま
  保持する形（存在型等）は初期範囲外とし、需要があれば拡張する
  （08 章 Q-08 の決定による）。
- フォールバック宣言されたメッセージのキー一覧を、生成モジュール内の
  定数として公開する（08 章 Q-04 の決定による）。

## 4.4 ディスパッチャ（任意）

ロケール値で分岐する関数群が欲しい場合だけ、別モジュールで生成する。

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Messages.Dispatch where

$(haraglideDispatcher defaultSettings
    { settingsDirectory = "messages"
    , settingsBaseLocale = "en"
    } ["en", "ja"])
```

```haskell
greeting :: Locale -> Text -> Text
inbox    :: Locale -> Int -> Text
```

- ディスパッチャは全ロケールの文言を含む。import した場合だけ
  バイナリに入る。
- ディスパッチャは全域関数とし、生成対象に無いロケールが渡された
  場合はベースロケールの文言を返す。これはディスパッチャを
  import する時点で明示的に選ぶ方針であり、通常のロケール決定では
  解決関数（4.5）で利用可能ロケールの中から選ぶことを推奨する
  （08 章 Q-09 の決定による）。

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
- エラー文言は英語のみとし、平易な表現と具体例を併記する
  （08 章 Q-10 の決定による）。
