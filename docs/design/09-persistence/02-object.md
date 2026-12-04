# 9.2. 保存オブジェクトと Envelope

## 9.2.1. オブジェクトの種類

| 種類 | 内容 | 署名 | 暗号化の鍵 |
| --- | --- | --- | --- |
| `Tx` | 一つの操作で生じたドメインイベントの列と、親の集合（9.3） | 作成した端末 | データ暗号化鍵 |
| `MergeTx` | 統合 Tx。イベントを持たない（9.3.3） | なし（内容は親から決定論的に導ける） | データ暗号化鍵 |
| `Attestation` | 端末が統合 Tx を検証した記録（端末・Epoch・検証日時） | 検証した端末 | データ暗号化鍵 |
| `KeyEnvelope` | 端末の鍵交換用の公開鍵で包んだデータ暗号化鍵・証憑暗号化鍵（9.8.3） | 包んだ端末 | なし（中身が包まれた鍵） |
| `RedactableValue` | 抹消できる値の本体（9.15） | なし（Tx 側のソルト付きハッシュで照合） | データ暗号化鍵 |
| `RecoveryPackage` | 復旧用に Organization Root 鍵と DEK・EEK を包んだもの（9.8.5） | 作成した端末 | 復旧鍵 |

Manifest（9.4）も同じ Envelope で包み、`store/manifests/` に別に置く。証憑の原本は保存オブジェクトにしない（9.1.3）。

## 9.2.2. Envelope

すべての保存オブジェクトは、次の Envelope に包んで保存する。バイト列の詳細は形式仕様（`docs/data-format.md`、DR-041）で公開する。

```
Envelope
  magic          "OWLOBJ"
  format         Envelope の形式の版（9.7）
  objectId       UUIDv7。内容から導かない不透明な識別子（DR-053）
  repository     Repository ID
  keyRef         鍵の種類と版（例：DEK v3）
  aead           AEAD のアルゴリズム ID と版（9.8.1）
  nonce          オブジェクトごとに乱数で生成
  ciphertext     AEAD(平文, 追加認証データ = magic‖format‖objectId‖repository‖keyRef‖aead)

平文（正規化 JSON）
  { "kind": "Tx", "body": { … }, "signature": { "alg": "ed25519/1", "peer": "…", "epoch": 12, "value": "…" } }
```

- **署名してから暗号化する。** 署名の対象は、用途を区別する文字列 `"owl/sig/1/" ‖ kind` と正規化した `body` を連結したバイト列とする。署名は暗号文の中に置き、構成員以外に作成した端末を見せない。
- 追加認証データに `objectId` と `repository` を含め、Envelope を別のオブジェクトや別の帳簿に差し替えても復号に失敗するようにする。
- 復号・署名の検証に失敗したオブジェクトは、正本として扱わない（NFR-SEC-016）。黙って読み飛ばさず、オブジェクトの ID と理由を報告する（9.6）。
- 暗号化に失敗したら保存しない。平文での保存に切り替えない。

## 9.2.3. 正規化 JSON

署名と決定性のため、平文の表現を一意に定める（DR-051）。

- RFC 8785（JSON Canonicalization Scheme）に従う。キーは辞書順、空白なし、UTF-8。
- JSON の数値は ±(2^53−1) の範囲の整数（版・Epoch・件数）だけに使う。**金額は最小通貨単位の 10 進の文字列**とする（`Int64` を超える金額も正確に表す）。
- 日付は `YYYY-MM-DD`、日時は UTC の ISO 8601（末尾 `Z`）とする。
- 構成子の表現は `Owl.Infrastructure.Codec` だけが決める。ドメインの型は `Generic` を導出するだけで、符号化のライブラリに依存しない。
  - 引数のない構成子は文字列、レコードは `{"tag", フィールド…}`、位置引数は `{"tag", "contents"}` とする。
  - スマートコンストラクタを持つ値オブジェクト（`Positive`・`Reason`・`ContentHash`・`DateRange`・`PolicyId` 等）は、復号でも同じ検証を通す。
- 復号した値を再び正規化して、元のバイト列と一致することを確かめる（一致しなければ不正な表現として拒否する）。

## 9.2.4. ハッシュ

用途ごとに別の型とし、アルゴリズム ID と版を持たせる。用途の違うハッシュは型が違うので比較できない（DR-052）。

| 型 | アルゴリズム ID | 対象 | 用途 |
| --- | --- | --- | --- |
| `TxDigest` | `sha256/tx/1` | Tx・統合 Tx の正規化した `body` | 親の参照、Manifest の末端、統合 Tx の ID、重複と Equivocation の判定（9.3） |
| `ManifestHash` | `sha256/manifest/1` | Manifest の正規化した `body` | Manifest の連鎖（9.4） |
| `ObjectHash` | `sha256/object/1` | Envelope のバイト列全体 | 鍵なしでできる照合：転送（9.11）、バックアップの検証（9.14） |
| `ContentHash` | `sha256/evidence/1` | 証憑の原本のバイト列 | 原本の同一性の確認、重複候補の検出（DEC-006） |
| `ChunkHash` | `sha256/chunk/1` | 転送する原本の暗号文の区切り | 原本の転送の再開と照合（9.11.8） |
| `RedactionHash` | `sha256/redaction/1` | ソルト‖値 | 抹消できる値の照合（9.15） |

- 因果関係の参照（親・末端）は平文の `body` の `TxDigest` で行い、Envelope のハッシュでは行わない。同じ Tx を別の端末が別の鍵の版や nonce で暗号化しても、参照は変わらない（統合 Tx の重複の除去、鍵の更新、データ移行で必要）。
- 保存データの破損は AEAD の認証で検出する。`ObjectHash` は鍵を持たない処理（owl-network-engine の転送、バックアップの照合）のためのものである。

```haskell
data Digest (p :: HashPurpose) = Digest { algorithm :: AlgorithmId, value :: ByteString }
type TxDigest = Digest 'TxPurpose
type ObjectHash = Digest 'ObjectPurpose
type ContentHash = Digest 'EvidencePurpose   -- 既存の ContentHash を置き換える
```

- 同じ用途でもアルゴリズム ID が違うハッシュは比較せず、`IncomparableHash` とする。アルゴリズムを変えるときは新しい ID を足し、古い ID の値も読めるようにする。
- オブジェクトの ID にハッシュを使わない（DR-053）。ハッシュは参照する側（親の参照・Manifest・バックアップの目録）に持たせる。
- 部分ハッシュは候補の絞り込みにだけ使い、同一性は全体のハッシュで確定する（6.21.5）。ハッシュが一致しても、業務上の同一の書類とは断定しない。
