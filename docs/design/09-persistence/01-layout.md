# 9.1. 正本の構成

## 9.1.1. 帳簿ディレクトリ

```
<book>/                                  # 帳簿 = このディレクトリ（NFR-LOC-003）
  owl.toml                               # 帳簿の識別（平文。秘密を含めない）
  store/                                 # Canonical Store（正本）
    objects/<先頭2文字>/<object-id>.owl  # 保存オブジェクト（9.2）。追記のみ
    manifests/<peer-id>.owl              # 端末ごとの最新の Manifest（9.4）
  profiles/<name>.toml                   # 取込プロファイル（DEC-009）。取込時に内容の写しを Tx に記録する
  .owl/                                  # 端末ローカル領域。正本ではない。バックアップの対象外
    config.toml                          # 端末ごとの設定（利用者名・表示言語）
    lock/  tmp/                          # 書込の排他と一時ファイル（9.5）
    quarantine/                          # 受信して検証前のデータ（9.11.6）
    cache/                               # 状態キャッシュ・検索用の索引（9.13）
    sandbox/<sandbox-id>/                # 仮想帳簿（6.24.8）。同期しない
    state/manifest-seen.toml             # 各端末について最後に受け入れた Manifest の番号（9.4.3）
```

端末の Peer ID は帳簿によらず端末に一つで、利用者のデータフォルダの `owl/device-id` に置く（`Owl.Infrastructure.Device`）。帳簿のフォルダを複製しても Peer ID は複製されない。公開鍵と秘密鍵の置き場は 9.8 で決める。

```toml
# owl.toml
[book]
format = 2
id = "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0"            # Repository ID（= BookId）
organization = "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e1"  # Organization ID
```

- 会計上の意味を持つ情報を TOML に置かない（DEC-004）。会計方針・勘定科目・帳簿設定・納税者の属性・法令の規則の採用は、イベントとして Tx に記録する。
- `owl.toml` の `book.id` は `BookCreated` の帳簿 ID と、`book.organization` は `OrganizationCreated` の組織 ID と一致しなければならない（INV-016）。
- `owl` は現在のディレクトリから上位へ `owl.toml` を探して帳簿を決める。`--book <dir>` または環境変数 `OWL_BOOK` で明示できる。複数の帳簿は別々のディレクトリであり、互いを参照しない（FR-BOOK-002）。

## 9.1.2. 正本・端末ローカル・派生データの区別

| 区分 | 場所 | 失われた場合 |
| --- | --- | --- |
| 正本 | `store/` | 他の端末またはバックアップから復元する（9.14） |
| 帳簿の識別 | `owl.toml` | 正本の `BookCreated`・`OrganizationCreated` から再作成できる |
| 端末ローカル | `.owl/config.toml`・`state/`・`owl/device-id` | 端末を登録し直す。`state/` が失われると巻き戻しの検出が弱まる（9.4.3） |
| 秘密鍵 | OS の資格情報ストア（9.8.2） | 復旧鍵で組織の鍵を取り戻し、端末を登録し直す |
| 派生データ | `.owl/cache/` | 正本から再構築する（9.13） |
| 検証前のデータ | `.owl/quarantine/` | 他の端末から再受信する |
| 仮想帳簿 | `.owl/sandbox/` | 失われても正本に影響しない。必要なら作り直す（6.24.8） |

## 9.1.3. 証憑の原本

証憑の原本は `store/` に置かない。登録した Storage Provider（9.12）に置き、正本には所在（暗号化した `EncryptedLocator`）と内容のハッシュだけを記録する（DEC-005）。ローカルの既定の保存先は、帳簿の作成時に `<book>/evidence/` を `LocalFilesystem` として登録する。これは他の保存先と同じ扱いの一つの保存先であり、正本の一部ではない。
