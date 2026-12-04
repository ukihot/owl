# 9.4. Manifest

Manifest は、端末が「自分の正本はこの末端の集合である」と署名した目録である（DR-051）。端末ごとに一つを持ち、Envelope（9.2）で暗号化して `store/manifests/<peer-id>.owl` に置く。

## 9.4.1. 形式

```json
{
  "kind": "Manifest",
  "body": {
    "format": 1,
    "repository": "…", "organization": "…",
    "peer": "0194d0aa-…",
    "seq": 128,
    "previous": { "alg": "sha256/manifest/1", "value": "…" },
    "epoch": 3,
    "tips": [ { "tx": "…", "digest": { "alg": "sha256/tx/1", "value": "…" } } ],
    "keys": { "dek": 2, "eek": 1 },
    "txCount": 18342,
    "createdAt": "2027-02-28T01:15:01Z"
  },
  "signature": { "alg": "ed25519/1", "peer": "0194d0aa-…", "epoch": 3, "value": "…" }
}
```

- `seq` は端末ごとに単調に増える。`previous` は直前の Manifest の `ManifestHash` で、同じ端末の Manifest を連鎖させる。
- `tips` は Tx DAG の末端の集合である。末端から親の `TxDigest` をたどれば、正本のすべての Tx が保護される（9.3.2）。全オブジェクトの一覧は持たない（10 万件の Tx でも Manifest は小さい）。
- `txCount` は末端から到達できる Tx の数であり、読込時の照合に使う。
- 他の端末の Manifest も受け取って保存する（9.11）。他の端末の末端を自分の正本に取り込むのは、Quarantine の検証の後だけである。

## 9.4.2. 目録の照合（CHK-INT-04）

読込時（9.6）に、自端末の最新の Manifest について次を確かめる。

| 検査 | 失敗した場合の分類 |
| --- | --- |
| Manifest の署名が検証でき、`peer`・`repository` が一致する | Error |
| `tips` のすべての Tx が存在し、`TxDigest` が一致する | Error（Tx の欠落・差し替え） |
| 末端から到達できる Tx の数が `txCount` と一致する | Error（途中の Tx の欠落） |
| `store/objects/` にあるが末端から到達できない Tx のうち、末端の子孫であるもの | Info（Manifest の更新の前に中断した Tx、9.5.3）。次の書込で Manifest に含める |
| それ以外の、末端から到達できない Tx | Warning。正本に含めない。`owl check --adopt` で Quarantine と同じ検証（9.11.6）を通したものだけを取り込み、新しい Manifest に署名する |

## 9.4.3. 巻き戻しの検出（FR-SYN-007）

正本は和集合で増えるだけなので、古い Manifest を受け取っても Tx は失われない。問題になるのは、端末が新しい記録を隠して古い状態を最新と主張することと、正本のディレクトリが古い複製で置き換えられることである。

| 状況 | 検出 | 扱い |
| --- | --- | --- |
| 他の端末の Manifest の `seq` が、以前に受け入れた値より小さい | `.owl/state/manifest-seen.toml` と比較 | 受け入れず、警告（`E-SYN-005 StaleManifest`） |
| 同じ端末・同じ `seq` で内容が違う Manifest | 同上 | Equivocation として拒否し、端末の侵害を疑う警告 |
| 自端末の Manifest の `seq` が、`manifest-seen.toml` の自端末の値より小さい | 起動時 | 正本が古い複製で置き換えられた可能性を警告し、他の端末との同期を促す。更新は止めない |
| 他の端末が持つ自端末の Manifest の `seq` が、自端末のものより大きい | 同期時 | 同上 |

`.owl/state/` を消すと、端末単独では巻き戻しを検出できない。他の端末と同期すれば検出できる。鍵を持つ者が正しく署名した記録や、端末の時計による日時は保証できない。この限界を `owl check` の出力と利用者向けの説明に明記し、改ざん不可能な記録を提供するとは主張しない（NFR-SEC-009）。
