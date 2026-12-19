# 9.3. Tx と Tx DAG

## 9.3.1. Tx の形式

一つのコマンドで生じたイベントは一つの Tx に記録する。Tx は相関 ID でもあり、集約をまたぐ判断（6.9.5 の J10 等）のイベントを関連付ける。

```json
{
  "format": 2,
  "repository": "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0",
  "organization": "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e1",
  "tx": "0195a3e8-1b2c-7d40-8e6f-9a1bf03d9a1c",
  "link": { "follows": { "tx": "0195a3e7-ff10-7a21-b3c4-5d6e7f8a9b0c", "digest": { "alg": "sha256/tx/1", "value": "9f2c…" } } },
  "peer": "0194d0aa-5b1e-7c3d-9e2f-1a2b3c4d5e6f",
  "epoch": 3,
  "actor": { "tag": "User", "contents": "owner" },
  "recordedAt": "2027-02-28T01:15:00Z",
  "command": "clear",
  "events": [
    { "type": "ClearingRecorded", "v": 1,
      "clearing": "0195a3e8-1b2c-7d41-a0b1-c2d36d0e5b38",
      "appliedOn": "2027-02-28",
      "allocations": [ { "origination": "…", "resolution": "…",
                         "amount": { "currency": "JPY", "minor": "600000" } } ] }
  ],
  "redactable": [ { "slot": "e0.memo", "hash": { "alg": "sha256/redaction/1", "value": "…" }, "object": "0195a3e8-…" } ]
}
```

- `peer` と `epoch` は署名の対象に含める。受信側は「Tx を作った時点の Epoch で、その端末が有効だったか」を判定する（6.22.2）。
- `actor` は主体の種類を区別する（`Declared`・`Registered`・`SignedIn`・`Approved`、6.25.2）。`SignedIn` はセッション ID を持つ（6.25.3）。パスキーを足す Tx は、主体とは別に `credentialProofs`（足すパスキーの所有の証明。ProofDigest に対する署名で、同じ Tx の公開鍵で検証する。権限には数えない、6.25.2）を持つ。`Approved` は承認（credential ID・authData・client data・署名）を持ち、承認は主体の証拠を除いた Tx の ApprovalDigest に対するものである。名乗り（`Declared`）は `contents` に名前そのものを持ち、従来の Tx の正規形を変えない。`credentialProofs` は空のとき欄自体を持たない。端末の署名は承認を含む Tx 全体に行う。
- `recordedAt` は端末の時計による記録日時であり、順序の根拠にしない（DR-013）。時計の正しさは保証しない（NFR-SEC-009）。
- イベントは型名と版（`v`）を持つ。取込イベントは、使用したプロファイルの内容の写しとそのハッシュを含む（FR-IMP-003）。
- 抹消できる値（摘要・取引先名・メモ・観測の原文等）は Tx に平文で持たず、ソルト付きのハッシュと値のオブジェクトの参照を `redactable` に持つ（9.15）。

## 9.3.2. 親子関係（link）

| 種類 | 形 | 用途 |
| --- | --- | --- |
| 最初の Tx | `{"genesis": true}` | 帳簿・組織の作成 |
| 通常の Tx | `{"follows": 親}` | 親はちょうど一つ。自端末の系列の末端 |
| 統合 Tx | `{"merges": [親…], "rule": "owl-merge/1", "order": [Tx…]}` | 競合のない分岐の自動統合（9.3.3） |
| 解決 Tx | `{"resolves": [親…], "order": [Tx…], "excluded": [Tx…]}` | 競合のある分岐を利用者が解決する（9.11.7） |

```haskell
data TxLink
  = Genesis
  | Follows TxRef
  | Merges (NonEmpty TxRef) MergeRule [Id 'KTx]
  | Resolves (NonEmpty TxRef) [Id 'KTx] [Id 'KTx]      -- 親・再生順・除外
data TxRef = TxRef (Id 'KTx) TxDigest
```

- 親は Tx ID と `TxDigest` の組で参照する。親の内容が差し替えられれば、子の参照が一致しなくなる。末端の `TxDigest` に署名すれば（9.4）、それまでのすべての Tx が保護される。
- 順序の根拠は親子関係だけとする。ファイルの列挙順・記録日時・Git のコミットに依存しない。

## 9.3.3. 統合 Tx

会計上の競合がない分岐は、統合 Tx を自動で作る（FR-DST-006）。統合の判定は既存の `mergeBranches`（MG1〜MG3、9.11.7）を使う。

**決定論的な内容**：統合 Tx の内容は、親の集合と統合規則の版だけから導く。主体・端末・署名・到着時刻・記録日時を含めない。

```
parents  = 末端の集合を Tx ID の順に並べたもの
base     = 先頭の親の系列
order    = base に含まれない Tx を、親子関係を満たす順（同順位は Tx ID の順）に並べたもの
tx       = UUIDv8( SHA-256("owl/merge-id/1" ‖ rule ‖ parents の (Tx ID, TxDigest) の列) )
body     = { format, repository, organization, tx, link: { merges: parents, rule, order } }
```

- 統合 Tx はイベントを持たず、会計上の新しい判断を含まない。
- 複数の端末が同じ分岐を統合すると、同じ ID・同じ内容の統合 Tx ができる。これを重複として一つにまとめる（FR-DST-010）。
- 統合 Tx には署名しない（内容は誰でも親から計算し直して検証できる）。どの端末がいつ検証したかは、別のオブジェクトの `Attestation`（端末の署名付き）に記録し、`owl log` に表示する（FR-DST-006）。

**現行の実装との差**：現行の `mergeBranches` は「統合を実行する端末の系列を先に並べる」ため、端末によって `order` が変わる。上の規則（Tx ID の順）に改め、統合 Tx に主体と記録日時を持たせないようにする（14 章の Phase 9）。

## 9.3.4. 重複と Equivocation

Tx ID が同じオブジェクトを二つ受け取ったときは、正規化した `body` の `TxDigest` で判定する。

| 状況 | 扱い |
| --- | --- |
| `TxDigest` が一致 | 重複。先に保存したものを残し、後のものを捨てる（FR-SYN-006） |
| `TxDigest` が異なる | Equivocation。後から来たものを拒否し、Quarantine に理由とともに残す。通常の Tx なら署名した端末の侵害を疑う警告を出す（FR-DST-010） |

同じ端末が同じ親に異なる二つの通常の Tx を作ること自体は不正ではない（バックアップから復元した端末などで起こる）。ID が違うので Equivocation ではなく、分岐として扱う。

## 9.3.5. 署名と Epoch の検証

| 検証 | 失敗した場合 |
| --- | --- |
| 署名が `peer` の公開鍵（Membership に登録されたもの）で検証できる | 拒否（`E-SYN-002 InvalidSignature`） |
| `epoch` で `peer` が有効（失効の Epoch より前）で、必要な権限を持つ | 拒否（`E-SYN-003 RevokedPeer`／`Unauthorized`） |
| `epoch` を定めた Membership のイベントが、その Tx の祖先にある | 拒否（知りえない Epoch の主張） |
| 統合 Tx の内容が、親から計算し直した内容と一致する | 拒否（`E-SYN-004 InvalidMerge`） |
| `actor` が `Approved` なら、承認が Tx の Epoch で有効な利用者とパスキーで検証できる。`SignedIn` なら、同じ端末の祖先にある有効期限内のセッションに属する。組織が本人確認を求める方針のとき、6.25.5 の操作が求める役割の `Approved` である | 拒否（`E-ACT-001`〜`009`、6.25.3, 6.25.4） |

失効前の Epoch で作られ、遅れて届いた Tx は受け入れる（FR-MEM-003）。
