# 9.15. 例外的な削除

確定記録は原則として変更しない。例外は `owl redact` だけで、署名済みの記録を書き換えずに行う（DEC-022, DEC-031）。

## 9.15.1. 抹消できる値

| 区分 | 内容 |
| --- | --- |
| 対象 | 摘要・取引先名・メモ等の自由記述の文字列、観測情報の原文のセル、証憑の原本の実体 |
| 対象外 | 金額・日付・勘定科目・識別子・関係・状態（会計上の不変条件と追跡可能性を壊すため） |

抹消できる値は、作成時から Tx に平文で持たず、次のように分けて保存する（9.3.1 の `redactable`）。

```
Tx（署名の対象）        slot・RedactionHash（sha256/redaction/1 の SHA-256(ソルト ‖ 値)）・値のオブジェクトの ID
RedactableValue        { ソルト, 値 }（データ暗号化鍵で暗号化。署名しない）
```

読込時に値のオブジェクトを復号し、Tx の `RedactionHash` と照合してから使う。一致しなければ値を使わず、Error とする。

## 9.15.2. 手順

```
1. owl redact <対象> --reason …
2. 対象に保存義務が残っていないか評価する（6.20.6 の releaseBlockers）。残っていれば E-PRS-002 ObligationActive で拒否する
3. 影響（表示が変わる情報、消えるオブジェクト・原本）を示し、確認を得る（--yes）
4. Redacted { targets, reason, obligationAssessment } を新しい Tx として記録する
5. 値のオブジェクトを削除する。原本なら所在の保存先から削除し、LocationRemoved を記録する
```

- ドメインの判断は `Owl.Domain.Redaction`（`RedactOriginal 証憑 理由 評価する日` → `OriginalRedacted 証憑 原本 理由 評価した日 削除した所在`）。保存義務の評価（`releaseBlockers`）が空でなければ `ObligationActive` で拒否し、削除した原本の証憑は `Redacted` の状態になる。同じ証憑の二度目の削除は `AlreadyRedacted` で拒否する。
- 署名済みの Tx は変わらないので、署名と Tx DAG の検証は抹消の後も通る。
- 値のオブジェクトの欠落は、`Redacted` で宣言したものなら正常、宣言していないものなら Error（CHK-INT-04）とする。
- 表示：抹消した値は `REDACTED`、原本は `Redacted`（紛失と区別する）と示す。
- 他の端末は `Redacted` を受け取ったら、自分の値のオブジェクトと原本を削除する。オフラインの端末・バックアップ・Git のアダプタに残った写しは消せない。この限界を確認の画面と `docs/redaction.md` に記載する。
- 鍵の破棄を抹消や保存義務の終了の手段にしない（DEC-031）。
