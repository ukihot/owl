# 6.22. Membership（組織と端末）

組織（Organization）は鍵と構成員の単位、端末（Peer）は OWL が動作する個々の端末である。どちらも納税者（6.18）・帳簿・利用者（Actor）とは別の概念とする。個人事業主なら、通常は 1 組織 = 1 納税者である。

## 6.22.1. Membership 集約

```haskell
data Membership = Membership                  -- 集約ルート（組織ごとに一つ）
  { organizationId :: OrganizationId
  , epoch :: Epoch                            -- 構成員の世代。追加・失効・権限の変更ごとに増える
  , members :: Map PeerId Member }

data Member = Member                          -- 子
  { peerId :: PeerId
  , signingKey :: PublicKey                   -- Ed25519。端末ごと
  , role :: Owner | Bookkeeper | Viewer
  , permissions :: Set Permission             -- 例：WriteAccounting, ManageMembership, RetrieveEvidence
  , grantedAt :: Epoch
  , revokedAt :: Maybe (Epoch, Reason) }
```

- 端末の追加・権限の変更・失効は、`ManageMembership` の権限を持つ端末が署名したイベントとして記録する（FR-MEM-005）。
- Epoch は Tx の署名対象に含める（9.3）。受信した Tx の正当性は「Tx を作った時点の Epoch で、その端末が有効だったか」で判定する。

## 6.22.2. 失効の判定

```haskell
validAt :: Membership -> PeerId -> Epoch -> Either MembershipError Member
```

- Tx の Epoch が、端末の失効の Epoch より前なら有効とする。失効前に正当に作られ、遅れて届いた Tx を拒否しない（FR-MEM-003）。
- 失効の Epoch 以降の Tx は Quarantine で拒否する（9.11.6）。
- 失効すると、データ暗号化鍵を新しい版に更新し（9.8.4）、以後の記録は失効した端末が復号できない鍵で暗号化する。既に取得された平文や鍵を遠隔で消去できるとは表示しない（FR-MEM-004）。

## 6.22.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MB1 | 少なくとも一つの有効な `Owner` を残す（最後の Owner は失効できない。先に別の Owner を加える） | FR-MEM-002 |
| MB2 | 構成員の変更は、変更時点で `ManageMembership` を持つ有効な端末の署名でだけ受け付ける | FR-MEM-005 |
| MB3 | 失効は取り消せない。同じ端末を戻す場合は新しい鍵で再登録する | FR-MEM-003 |
| MB4 | 分岐中（9.11.7）の構成員の変更は、安全に確定できない限り拒否する | FR-DST-009 |
| MB5 | 発見しただけの端末（mDNS）を構成員として扱わない。登録（ペアリング）だけが構成員を作る | FR-MEM-001 |

## 6.22.4. ペアリング

1. 既存の端末（Owner）で `owl peer invite` を実行し、一回限りの招待コード（組織 ID・帳簿 ID・招待の秘密・期限）を表示する。
2. 新しい端末で `owl peer join <コード>` を実行する。新しい端末は Peer 署名鍵を生成し、公開鍵を招待の秘密で認証して送る（9.10.3）。
3. 既存の端末が `PeerAdded`（新しい Epoch）に署名し、データ暗号化鍵を新しい端末の公開鍵で包んで渡す（9.8.3）。
4. 招待コードは一度使ったら無効になる。期限切れも拒否する。

## 6.22.5. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `CreateOrganization`（帳簿の作成時） | `OrganizationCreated`（最初の端末を Owner とする） |
| `InvitePeer` | `PeerInvited`（招待 ID・期限・招待の秘密のハッシュ。秘密そのものは含めない） |
| `AddPeer` | `PeerAdded` |
| `ChangePeerRole` | `PeerRoleChanged` |
| `RevokePeer` | `PeerRevoked`（同じ Tx で `DataKeyRotated`） |
| `RecoverOwner` | `OwnerRecovered`（Organization Root 鍵の署名。9.8.5）。利用者のパスキーの初期化を求めたときは同じ Tx に `ActorCredentialsReset`（6.25） |
| `RotateDataKey` | `DataKeyRotated`（鍵そのものは含めず、版と包んだ鍵の参照だけ） |

## 6.22.6. テスト観点

- 失効前の Epoch で作られ遅れて届いた Tx を受け入れ、失効後の Epoch の Tx を拒否する。
- 権限のない端末による構成員の変更、最後の Owner の失効、失効の取消を拒否する。
- 分岐中の構成員の変更を拒否する。
- 失効後の記録が新しい鍵の版で暗号化される。
