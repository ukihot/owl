# 6.25. Actor（利用者と本人確認）

利用者（Actor）は操作を行う人である。端末（Peer、6.22）・組織（Organization）・納税者（6.18）とは別の概念とし、互いに置き換えない。Peer の署名は「どの端末が記録したか」を、Actor の承認は「登録した利用者が本人確認のうえで承認したか」を示す。本人確認はスマートフォンのパスキーで行い、`packages/hasskey` を使う（DEC-036）。本節は P1 である（8.25）。

## 6.25.1. ActorRegistry 集約

```haskell
data ActorRegistry = ActorRegistry           -- 集約ルート（組織ごとに一つ。Membership と同じ組織に属する）
  { organizationId :: OrganizationId
  , approvalPolicy :: ApprovalPolicy
  , actors :: Map ActorId Actor }

data ApprovalPolicy = ApprovalOptional | ApprovalRequired

data Actor = Actor                           -- 子
  { actorId :: ActorId                       -- UUIDv7
  , displayName :: Text                      -- 表示用。識別子にしない
  , role :: ActorRole                        -- Owner | Member
  , credentials :: Map CredentialId ActorCredential
  , registeredAt :: Epoch
  , retiredAt :: Maybe (Epoch, Reason) }

data ActorCredential = ActorCredential       -- 子の子
  { credentialId :: CredentialId             -- 認証器が返した credential ID（不透明なバイト列）
  , publicKey :: ES256Key                    -- P-256 の公開鍵。hasskey の検証に渡す
  , label :: Text                            -- 例：「iPhone」。表示用
  , addedAt :: Epoch
  , revokedAt :: Maybe (Epoch, Reason) }
```

- 構成子は公開しない。Actor と ActorCredential は ActorRegistry のメソッド経由でだけ作成・変更する（§4）。
- 状態の変更は Membership と同じ Epoch を進める（Tx の `epoch` で、その時点の利用者とパスキーを判定するため）。
- パスキーの秘密鍵・生体情報・PIN は扱わない。帳簿に残るのは公開鍵・credential ID・表示用のラベルだけである。

### RP ID

RP ID は組織の識別子から導く。

```
owl.<Organization ID（小文字の UUID）>.hasskey.invalid
```

- hasskey の `mkLocalRealm "owl" organizationId` で作る。組織の識別子は正本にあるので、全端末が同じ RP ID を得る。hasskey の realm ファイルは使わない。
- 組織ごとに RP ID が分かれるので、ある組織のパスキーで別の組織の記録を承認できない。
- `.invalid` は予約された名前で、ドメインの取得も名前解決もいらない（hasskey `docs/relying-party-ids.md`）。

## 6.25.2. 記録の主体

共有カーネルの `Actor`（5.4）のうち利用者を表す `User` は、次の `ActorClaim` を持つ。Tx の `actor`（9.3.1）はこれを記録する。

```haskell
data ActorClaim
  = Declared Text                            -- 名乗り。登録外の名前（OWL_USER 等、10 章）
  | Registered ActorId                       -- 登録した利用者を名乗った。本人確認はない
  | Approved ActorId ActorApproval           -- 本人確認のうえ、この Tx の内容を承認した

data ActorApproval = ActorApproval
  { approvalCredential :: CredentialId
  , authenticatorData :: ByteString          -- 認証器の authData（生のバイト列）
  , clientDataJSON :: ByteString             -- hasskey の client data（生のバイト列）
  , signature :: ByteString }                -- ES256、DER
```

- `Declared` と `Registered` を、本人確認済みとして表示しない（FR-ACT-003）。表示は「名乗り」「登録した利用者（本人確認なし）」「本人確認済み」を区別する（`presentActorClaim`）。
- 統合 Tx（9.3.3）の主体は持たない。統合 Tx の ID に主体を混ぜない規則は変わらない。

### 承認の対象（チャレンジ）

```
ApprovalDigest = SHA-256( "owl/actor-approval/1" ‖ 正規化した Tx（actor.approval を除き、actor の ActorId を含む） )
```

- アルゴリズム ID は `sha256/actor-approval/1`（9.2.4 の用途別のハッシュ）。
- Tx の内容（帳簿・組織・親・Epoch・端末・コマンド・イベント・抹消できる値のハッシュ）をすべて含むので、承認を別の Tx に移せない。
- hasskey の client data は `{"type":"webauthn.get","challenge":<ApprovalDigest の base64url>,"origin":"hasskey:<RP ID>","crossOrigin":false}` であり、検証側は同じバイト列を作り直して一致を確かめる。
- Peer の署名は、承認を含む Tx 全体に対して行う（承認の後に署名する）。

## 6.25.3. 承認の検証

```haskell
verifyApproval
  :: ActorRegistry -> Epoch -> RPId -> ApprovalDigest -> ActorId -> ActorApproval
  -> Either ActorError ApprovedBy
```

純粋関数で、hasskey の純粋な検証（`Hasskey.WebAuthn`）を使う。次をすべて確かめる。

| 検証 | 失敗 |
| --- | --- |
| Tx の Epoch で、利用者が登録済みで停止していない | `E-ACT-004 UnknownActor`／`ActorRetired` |
| Tx の Epoch で、credential がその利用者のもので停止していない | `E-ACT-005 CredentialRevoked` |
| `clientDataJSON` が、RP ID と ApprovalDigest から作り直した client data と一致する | `E-ACT-003 ApprovalInvalid` |
| authData の RP ID のハッシュ・UP・UV | `E-ACT-003 ApprovalInvalid` |
| 署名が credential の公開鍵で検証できる（DER は厳密に解析する） | `E-ACT-003 ApprovalInvalid` |
| 操作が求める役割を、利用者が Tx の Epoch で持つ（6.25.4） | `E-ACT-006 ApproverNotPermitted` |

- 自端末で作る Tx は、確定の前に同じ関数で検証する。受信した Tx は Quarantine の「承認」の段階（9.11.6）で検証する。
- 署名カウンターは記録するが判定に使わない（同期するパスキーは 0 のまま）。
- 承認の検証は、利用者が操作を承認したことを示す。記録の内容が正しいこと、電子署名法上の電子署名であることは示さない（FR-ACT-004、NFR-SEC-009）。

## 6.25.4. 本人確認を求める操作

`ApprovalRequired` のとき、次のコマンドの Tx は `Approved` でなければ確定できない（`requiredApproval :: Command -> Maybe ActorRole`）。

| コマンド | 承認できる役割 |
| --- | --- |
| `InvitePeer`・`AddPeer`・`ChangePeerRole`・`RevokePeer`（6.22） | Owner |
| `RegisterActor`・`ChangeActorRole`・`RetireActor`・`AddCredential`・`RevokeCredential`・`ChangeApprovalPolicy` | Owner |
| `RotateDataKey`（9.8.4） | Owner |
| `ClosePeriod`・`ReopenPeriod`（6.11） | Owner, Member |
| 会計方針の変更（6.6） | Owner, Member |
| `Redact`（9.15） | Owner |
| `ResolveBranches`（9.11.7） | Owner, Member |

- 通常の記帳には求めない（FR-ACT-005、FR-DST-002）。
- `ApprovalOptional` のときも、利用者は任意の操作を承認できる（`owl ... --approve`）。
- 判断は `decide` の前のドメインサービス `ApprovalService.checkApproval` が行い、各集約の `decide` は承認を知らない。集約を迂回する経路がないよう、Tx を確定する唯一の入口（`Application.Command.Run`）で必ず呼ぶ。

## 6.25.5. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| AU1 | `ApprovalRequired` に変える時点で、パスキーを持つ有効な Owner が少なくとも一人いる | FR-ACT-005 |
| AU2 | `ApprovalRequired` の間、最後の Owner の最後の有効なパスキーを停止できない。最後の Owner を停止・降格できない | FR-ACT-002, FR-ACT-005 |
| AU3 | 承認は、その Tx の ApprovalDigest に対するものだけを受け付ける | FR-ACT-004 |
| AU4 | 承認は、Tx の Epoch で有効な利用者と credential でだけ受け付ける。停止の前の Epoch で作られ遅れて届いた Tx は受け入れる | FR-ACT-002, FR-ACT-004 |
| AU5 | `ApprovalRequired` のとき、6.25.4 のコマンドは求める役割の `Approved` でなければ確定しない。本人確認できないときに省かない | FR-ACT-005, NFR-SEC-016 |
| AU6 | `Declared`・`Registered` を本人確認済みとして表示しない | FR-ACT-003 |
| AU7 | パスキーの登録の初期化（`ActorCredentialsReset`）は、Organization Root 鍵の署名による復旧（`RecoverOwner`、9.8.5）と同じ Tx でだけ行える | FR-ACT-007 |
| AU8 | 停止（利用者・パスキー）は取り消せない。同じパスキーを戻す場合は新しく登録する | FR-ACT-002 |

## 6.25.6. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `RegisterActor` | `ActorRegistered`（Actor ID・表示名・役割） |
| `ChangeActorRole` | `ActorRoleChanged` |
| `RetireActor` | `ActorRetired`（理由） |
| `AddCredential` | `CredentialAdded`（credential ID・公開鍵・ラベル） |
| `RevokeCredential` | `CredentialRevoked`（理由） |
| `ChangeApprovalPolicy` | `ApprovalPolicyChanged` |
| `RecoverOwner`（6.22.5）に付随 | `ActorCredentialsReset`（対象の利用者。停止したパスキーの一覧） |

### パスキーの登録の手順

1. `owl actor passkey add <actor>` で、hasskey の `register`（makeCredential、ES256・discoverable・UV 必須）を行う。ユーザーハンドルは Actor ID のバイト列、表示名は Actor の表示名とする。
2. 続けて同じパスキーで `AddCredential` の Tx を承認する（getAssertion。スマートフォンでの確認は 2 回になる）。登録したパスキーが実際に使えることを、記録の確定の前に確かめる。
3. `ApprovalRequired` のときは、2 の承認に加えて、既存の Owner の承認を求める（6.25.4）。一つの Tx に承認は一つなので、新しいパスキーの所有の確認は `CredentialAdded` の前に検証だけを行い（承認を Tx に残さない）、Tx は既存の Owner が承認する。

### 初めての設定

`owl init`（帳簿の作成）の後、`owl actor register` と `owl actor passkey add` を案内する。設定しなくても記帳はでき、主体は `Declared` になる。`owl actor policy require` で `ApprovalRequired` にする。この変更自体が承認を求める（FR-ACT-005）。

## 6.25.7. 照会

- `ActorView`：利用者・役割・パスキー（ラベル・登録した Epoch と Tx・停止）・方針。
- `ApprovalExplanation`：Tx ごとの主体の種類、承認した利用者とパスキー、検証の結果と検証した時刻、承認を求めた規則（6.25.4 の行）。`owl log` と説明系の照会（6.13）に主体の種類を必ず表示する。
- 過去の時点の利用者・パスキーは、その時点の Epoch で示す。現在停止しているパスキーによる過去の正当な承認を、無効だったかのように見せない。

## 6.25.8. 基盤（hasskey との境界）

- 本人確認の IO は `Infrastructure.Passkey` が担う：hasskey の呼出し、QR の表示（TUI では View に QR の行列を渡す）、進捗（`WaitingForPhone`・`PhoneNearby`・`ChannelEstablished`）の通知。プレゼンテーション層は hasskey を import しない。
- hasskey は owl（Haskell）のプロセスで動かす。本人確認の通信（BLE の受信・規格の中継サービスへの WebSocket）は、端末間の同期ではなく、鍵と判断を Haskell の外に出さないため、hushway に担わせない（DEC-025・DEC-036、NFR-SEC-011）。
- hushway や同期が止まっていても本人確認はできる。本人確認ができなくても、通常の記帳は止まらない。
- 未対応の OS（hasskey の BLE 受信がない環境）では `E-ACT-002 ApprovalUnavailable` で拒否する。

hasskey の API（承認のために使うもの）：

| API | 目的 |
| --- | --- |
| `authenticateChallenge`（呼出し側が与えるチャレンジ） | ApprovalDigest をチャレンジにする（6.25.2） |
| `AssertionEvidence`（authData・clientDataJSON・署名・credential ID の生のバイト列） | `ActorApproval` として Tx に残す |
| `verifyEvidence`（純粋関数） | 他の端末での検証（6.25.3） |
| `es256KeyBytes`・`es256KeyFromBytes` | `ActorCredential` の公開鍵の保存 |

## 6.25.9. テスト観点

- 承認の正常系：自端末で確定し、別の端末の Quarantine でも受け入れる。
- 異常系：別の Tx への承認の移し替え、Tx の 1 バイトの改変、client data の改変（challenge・origin・type）、RP ID の違う承認（別の組織）、UV のない承認、停止後の Epoch のパスキー・利用者、役割の足りない承認、未知の credential、DER の不正。
- 停止の前の Epoch で作られ遅れて届いた承認を受け入れる（AU4）。
- `ApprovalRequired` で、承認のない重要な操作を拒否し、通常の記帳を受け付ける（AU5）。本人確認ができない状況（基盤の失敗を注入）で、承認なしの確定に切り替わらない。
- AU1・AU2・AU7・AU8 の拒否。
- `Declared`・`Registered` が本人確認済みとして表示されない（AU6）。
- ベクタ：hasskey のテストと同じく、独立した実装（Node の OpenSSL）で作った assertion を使う。実機のスマートフォンを要するテストを `cabal test` に含めない。
