# ハラグライド（haraglide）要件定義

Haskell 向け i18n ライブラリ「ハラグライド」の要件定義書。
将来 Hackage に公開することを前提に、特定のアプリケーションに依存しない
汎用ライブラリとして定義する。

状態: **実装済み**（0.1.0.0）。要件定義として保持し、実装との差異があれば本書を更新する。
初期版の範囲に関する決定は [08-open-questions.md](08-open-questions.md) に集約する。

## 一言で言うと

ロケールごとの JSON メッセージ定義から、コンパイル時に型付きの
メッセージ関数を生成するライブラリ。生成物はリポジトリに入れず、
翻訳の欠落やプレースホルダの不一致は実行時ではなくコンパイル時に
エラーになる。ロケールは暗黙に解決されるグローバル状態ではなく、
呼び出し側が一度だけ決める明示的な値である。

着想の出発点は Paraglide JS（inlang）だが、仕様・コード・文言の
コピーはしない。Paraglide が抱える課題を分析し（
[02-architecture.md](02-architecture.md)）、その根本原因を避ける
アーキテクチャを Haskell の型システムと Template Haskell で構成する。

## 目次

| 章 | 内容 |
| --- | --- |
| [01-purpose-and-users.md](01-purpose-and-users.md) | 目的と非目的、想定利用者、ユースケース |
| [02-architecture.md](02-architecture.md) | Paraglide の課題分析とアーキテクチャ方針 |
| [03-message-format.md](03-message-format.md) | JSON メッセージ定義の仕様 |
| [04-generated-api.md](04-generated-api.md) | 生成される API の形 |
| [05-requirements.md](05-requirements.md) | 機能要件・非機能要件 |
| [06-alternatives.md](06-alternatives.md) | 代替案との比較と採用理由 |
| [07-hackage-release.md](07-hackage-release.md) | Hackage 公開を見据えた事項 |
| [08-open-questions.md](08-open-questions.md) | 初期版の範囲に関する決定と残論点 |

## 設計原則（要約）

1. **生成物をコミットしない。** 生成はコンパイル時（Template Haskell）に
   行い、JSON ファイルへの依存をビルドシステムに追跡させる。
2. **ロケールは明示的な値。** メッセージ関数は純粋関数であり、
   ロケール決定は呼び出し側の外殻で一度だけ行う。
3. **欠落はコンパイル時エラー。** 実行時フォールバックで隠さない。
   フォールバックは明示的に宣言した場合だけ許す。
4. **ロケール単位で分割できる。** 使わないロケールの文言を
   バイナリに抱え込まない。
5. **翻訳者は JSON だけ触る。** コードが分からない人でも翻訳でき、
   文脈説明（コメント）を定義の中に持てる。
6. **依存は最小限。** プラグイン機構やプロジェクト設定の層を持たない。
