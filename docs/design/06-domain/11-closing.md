# 6.11. Closing（締め）

## 6.11.1. PeriodClose 集約

```haskell
data PeriodClose = PeriodClose
  { closeId :: Id 'KClose
  , target :: ClosePeriod PeriodId | CloseYear FiscalYearId
  , sequenceNo :: Int                       -- 同一期間の何回目の締めか（FR-CLS-018）
  , checks :: [CheckResult]                 -- 締め時点の検証結果の写し
  , acknowledgements :: [Ack]               -- 承認した警告・未検証項目と理由（FR-CLS-012）
  , policies :: [PolicyRef]                 -- 適用した方針（FR-CLS-014）
  , reports :: [Id 'KReport]                -- 同時に確定した試算表・貸借対照表・損益計算書
  , status :: Active | Reopened Reason }    -- 締め日時・主体は Tx から

data Ack = Ack { checkId :: CheckId, reason :: Reason }
```

締めは、`PeriodClosed` を含む Tx を正本に原子的に保存した時点で成立する（9.5）。参照名 `close/<期間>`（再締めは `close/<期間>-r<n>`、年度は `close/FY<年>`）は、締めのイベントを含む Tx を指す名前として正本から導く（6.14.1）。その Tx の祖先を再生すれば、締め時点の帳簿状態を再現できる（FR-CLS-013, 6.14）。分岐中は締められない（9.5.2）。

## 6.11.2. 締めの手順（decide 内）

```
1. readiness ← evaluate(期間)                       -- 第7章の期間スコープ検証
2. Error が一つでもあれば                     → E-CLS-001 CloseBlocked { findings }   （FR-CLS-011, AC-044）
3. Warning・NotChecked で未承認のものがあれば → E-CLS-002 Unacknowledged { checks }（FR-CLS-012, AC-048）
4. 同じ期間が既に締め済み            → E-CLS-003 AlreadyClosed { closeId }    （FR-CLS-015）
5. 直前の期間が未締め                → E-CLS-004 PreviousPeriodOpen          （PR 順序）
6. PeriodClosed ＋ ReportFinalized ×3（TB/BS/PL）を一つの Tx として返す
（Application：Tx の原子的な保存。9.5）
```

全体が一つの Tx であるため、失敗・中断時に不完全な締め状態は残らない（FR-CLS-016, INV-014）。

年度の締め（`CloseYear`）は、年度内の全月次期間の締めを前提とし、次年度が存在しなければ `FiscalYearAdded` を同じ Tx に含める（7.4：次年度への繰越）。

## 6.11.3. 再開（DEC-023）

| ID | 規則 | 要件 |
| --- | --- | --- |
| CL1 | 再開は理由を必須とする。締め記録は削除されず `Reopened` になる。 | FR-CLS-017 |
| CL2 | 再開できるのは最後に締めた期間のみ（逆順）。年度が締め済みなら先に年度を再開する。以前の締めの記録とその参照名は残る。 | DEC-023 |
| CL3 | 再締めは新しい締め記録（`sequenceNo + 1`）となり、以前の締め結果と区別できる。 | FR-CLS-018 |

## 6.11.4. 締めの意味の表示

締め完了時の表示には、「定義された検証条件を満たした（または理由付きで承認した）こと」を意味し、経済的事実の完全性・判断の正当性・法令準拠を保証しないことを明記する（FR-CLS-019）。

## 6.11.5. 未決済債権債務の扱い

正常な未決済債権債務（消込の不整合がないもの）は `CHK-OPN-01`（情報）であり、締めを妨げない（FR-CLS-004, AC-045）。消込の不整合（過剰消込、補助元帳不一致）は Error である。
