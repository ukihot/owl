# 6.31. AgentActor と承継アクセス（エージェント主体・死後承継）

AI／エージェントが起票し人間が承認する分担と、死亡・承継時のアクセスを扱う設計。要件は 8.30（FR-AGT-*、FR-LEG-*）。生成AIによる会計判断の自動化は対象外（DEC-016）であり、ここでは主体の区別、権限の範囲、承認の記録だけを定める。

## 6.31.1. 主体の拡張

- Actor（6.25）の主体の種類に、エージェント起票を区別する表示を追加する。確定した記録の主体は「起票したエージェント」と「承認した人間の主体の種類（名乗り／サインイン中／本人確認済み）」の組として残し、どちらか一方だけを表示しない。
- エージェントはパスキーの保有者にならない。本人確認済みの承認は人間の利用者だけが行える（6.25 の不変条件を変えない）。
- エージェントの起票は下書き（未確定）として保持し、正本（Canonical Store）への確定は人間の操作による。受信した Tx の検証（Quarantine）でも、エージェント起票・人間承認の組を検証できる形にする。

## 6.31.2. 型（案）

```haskell
data AgentActor = AgentActor
  { agentId :: Id 'KAgentActor
  , agentName :: Text
  , agentResponsible :: ActorId        -- 運用する人間の利用者
  , agentScope :: [AgentPermission]    -- DraftFact | DraftJournal | ProposeDecision | ReadOnly
  , agentValidTo :: Maybe Day
  , agentState :: AgentActive | AgentSuspended | AgentRevoked
  }

data SuccessionAccessPolicy = SuccessionAccessPolicy
  { policySuccessor :: Text            -- 承継先の指定（連絡先等の参照。秘密は含めない）
  , policyTrigger :: Text              -- 発動条件の記述
  , policyScope :: Text                -- 承継する範囲
  , policyKeyCustody :: KeyCustody     -- 分割保管／預託／事前配布などの方法の記録
  , policyApprovedBy :: ActorClaim     -- 本人確認済みの承認（6.25）
  }
```

## 6.31.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| AG1 | エージェントの起票だけでは記録は確定しない。確定には人間の利用者の操作が必須 |
| AG2 | 許可範囲外の操作は拒否し、拒否を記録する。停止・失効後の起票は受け付けない |
| AG3 | エージェントが承認の主体として表示される経路を作らない |
| AG4 | 承継アクセスの方針の記録・変更には本人確認済みの承認が必須。秘密そのものを帳簿に記録しない |
| AG5 | 承継の発動は記録として残り、発動後の利用者登録は通常の招待手順（6.25）を通る |

## 6.31.4. 既存集約との関係

- Actor（6.25）：主体の種類と承認の検証を拡張する。組織の方針で、エージェント起票の確定に本人確認済み承認を必須にできる。
- Membership（6.22）：エージェントが使う端末は Peer として登録し、失効は Membership と AgentActor の両方で効く。
- Preservation（6.20）：承継後も保存義務の評価と税務調査向け出力を継続できる。
- EntityLifecycle（6.29）：事業承継を伴う場合は承継イベントと接続する。

## 6.31.5. テスト観点

- エージェント起票が人間の確定なしに正本へ入らないこと。
- 範囲外操作の拒否と記録、失効後の起票拒否。
- 主体表示で起票者と承認者が区別されること。
- 方針未設定時の警告表示と、本人確認なしの方針変更の拒否。
