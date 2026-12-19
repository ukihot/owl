# 6.25. Actor（利用者と本人確認）

利用者（Actor）は操作を行う人である。端末（Peer、6.22）・組織（Organization）・納税者（6.18）とは別の概念とし、互いに置き換えない。Peer の署名は「どの端末が記録したか」を、Actor のサインインと承認は「登録した利用者が本人確認したか」を示す。本人確認はスマートフォンのパスキーで行い、Hackage の `hasskey` を使う（DEC-036）。本節は P1 である（8.25）。

本人確認は二つの粒度で使い分ける。

| 粒度 | いつ | スマートフォンでの確認 | 示すこと |
| --- | --- | --- | --- |
| サインイン（6.25.3） | 日常の作業の始まりに一度 | 1 回。以後は有効期限まで不要 | その利用者のパスキーが、この端末でのセッションを始めた。セッション中の記録が本人のものであることは、端末の署名による申告である |
| 承認（6.25.5） | 重要な操作を確定するたび | 操作ごとに 1 回 | その利用者のパスキーが、この記録の内容そのものを承認した |

通常の記帳はサインインで足り、ネットワークにつながらなくても止まらない。重要な操作（6.25.5）だけが承認を求める。

## 6.25.1. ActorRegistry 集約

```haskell
data ActorRegistry = ActorRegistry           -- 集約ルート（組織ごとに一つ。Membership と同じ組織に属する）
  { organizationId :: OrganizationId
  , approvalPolicy :: ApprovalPolicy
  , actors :: Map ActorId Actor }

data ApprovalPolicy = ApprovalOptional | ApprovalRequired

data Actor = Actor                           -- 子
  { actorId :: ActorId                       -- UUIDv7。パスキーのユーザーハンドルにも使う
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

data ActorInvitation = ActorInvitation       -- 子。一回限り
  { invitationId :: InvitationId
  , target :: NewActor Text ActorRole        -- 新しい利用者として参加する
            | ExistingActor ActorId          -- 既存の利用者がパスキーを足す（新しいスマートフォン等）
  , secretHash :: Digest                     -- 招待の秘密のハッシュ（sha256/actor-invitation/1）。秘密そのものは記録しない
  , expiresAt :: UTCTime                     -- 発行した端末の時計による。既定 24 時間
  , consumedBy :: Maybe TxRef }
```

- 構成子は公開しない。Actor と ActorCredential は ActorRegistry のメソッド経由でだけ作成・変更する（§4）。
- 状態の変更は Membership と同じ Epoch を進める（Tx の `epoch` で、その時点の利用者とパスキーを判定するため）。利用者の登録・役割・引退・パスキーの追加と停止・方針・招待・参加・復旧は、含む Tx で Epoch を一度だけ進める（Membership の変更と同じ Tx なら合わせて一度）。サインイン・サインアウトは権限の構成を変えないので Epoch を進めない。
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
  | SignedIn ActorId SessionId               -- サインイン中の利用者（6.25.3）。本人確認はセッションの開始時
  | Approved ActorId ActorApproval           -- 本人確認のうえ、この Tx の内容を承認した（6.25.5）

data ActorApproval = ActorApproval
  { approvalCredential :: CredentialId
  , authenticatorData :: ByteString          -- 認証器の authData（生のバイト列）
  , clientDataJSON :: ByteString             -- hasskey の client data（生のバイト列）
  , signature :: ByteString }                -- ES256、DER
```

- 表示は「名乗り」「登録した利用者（本人確認なし）」「サインイン中（セッションの開始時に本人確認）」「承認済み（この記録を本人確認のうえ承認）」を区別する（FR-ACT-003）。下の段を上の段として表示しない。
- 保存形式（9.3.1）：名乗りは従来の `{"tag":"User","contents":名前}` のまま保存し、既存の Tx の正規形を変えない。登録・サインイン・承認は `contents` に主張のオブジェクト（`{"tag":"Registered","contents":ActorId}` など）を持つ。`credentialProofs` は空のとき欄自体を持たない。
- 統合 Tx（9.3.3）の主体は持たない。統合 Tx の ID に主体を混ぜない規則は変わらない。

### 承認の対象（チャレンジ）

```
ApprovalDigest = SHA-256( "owl/actor-approval/1" ‖ 正規化した Tx（actor の証拠を除き、actor の ActorId を含む） )
```

- アルゴリズム ID は `sha256/actor-approval/1`（9.2.4 の用途別のハッシュ）。
- Tx の内容（帳簿・組織・親・Epoch・端末・コマンド・イベント・抹消できる値のハッシュ）をすべて含むので、承認を別の Tx に移せない。主体の段の表し方（登録・サインイン・承認）は Actor ID だけにそろえてからハッシュするので、承認の対象は「誰が承認するか」で決まり、段の表し方では変わらない。
- 承認の対象は Tx の内容そのものなので、実行は下書きと確定の二段で行う：まず下書きで判断してイベントを決め、その Tx に対する承認（と所有の証明）をスマートフォンで得て、検証済みの承認で判断し直し、イベントが下書きと一致するときだけ確定する。下書き用の承認は確定に使えず、受信側も証拠のない承認を受け付けない。本人確認が失敗したら何も変更しない。
- hasskey の client data は `{"type":"webauthn.get","challenge":<ApprovalDigest の base64url>,"origin":"hasskey:<RP ID>","crossOrigin":false}` であり、検証側は同じバイト列を作り直して一致を確かめる。
- Peer の署名は、承認を含む Tx 全体に対して行う（承認の後に署名する）。

### パスキーの所有の証明（権限ではない）

パスキーを足す Tx（`CredentialAdded` を含む Tx：`AddCredential`・`JoinActor`・`RecoverOwner` に付随するもの）は、主体とは別に、足すパスキーの所有の証明を一つずつ持つ。

```haskell
data CredentialProof = CredentialProof       -- Tx の credentialProofs に、足すパスキーごとに一つ
  { proofCredential :: CredentialId
  , authenticatorData :: ByteString
  , clientDataJSON :: ByteString
  , signature :: ByteString }

ProofDigest = SHA-256( "owl/credential-proof/1" ‖ 正規化した Tx（actor の証拠と credentialProofs を除く） )
```

- 新しいパスキーは、Tx の Epoch の時点ではまだ登録されていない。そこで所有の証明は、Tx の Epoch の登録簿ではなく、**同じ Tx の `CredentialAdded` にある公開鍵**で検証する（`verifyCredentialProof`）。RP ID・UP・UV・client data・署名の検証は承認（6.25.4）と同じ。
- 所有の証明は、その公開鍵に対応する秘密鍵を持つ認証器が、この Tx に同意したことだけを示す。**権限には数えない**。Tx の権限は、主体（Tx の Epoch で有効な利用者とパスキーによる承認）・招待・Organization Root 鍵の署名のどれかで、6.25.5 の規則に従って別に示す。パスキーは、自分を登録する Tx を自分で認可できない（AU12）。
- ハッシュの前置きが承認（`owl/actor-approval/1`）・サインイン（`owl/actor-session/1`）と違うので、所有の証明を承認やサインインとして流用できず、その逆もできない。
- 足したパスキーは、その Tx を適用した後の Epoch から、承認とサインインに使える。

## 6.25.3. サインイン（日常の本人確認）

日常の作業は、サインインで始める。スマートフォンでの確認は 1 回で、以後は有効期限まで記録ごとの確認はいらない。

```haskell
data ActorSession = ActorSession             -- ActorRegistry の子。イベントから導く
  { sessionId :: SessionId                   -- UUIDv7
  , actorId :: ActorId
  , peer :: PeerId                           -- サインインした端末。セッションは端末をまたがない
  , startedAt :: UTCTime
  , expiresAt :: UTCTime                     -- 開始から最大 12 時間（端末ごとの設定で短くできる）
  , evidence :: ActorApproval                -- SessionDigest に対するパスキーの署名
  , endedBy :: Maybe TxRef }                 -- サインアウト
```

```
SessionDigest = SHA-256( "owl/actor-session/1" ‖ 組織 ID ‖ 帳簿 ID ‖ 端末 ID ‖ セッション ID ‖ Actor ID ‖ startedAt ‖ expiresAt ‖ Epoch )
```

手順：

1. 端末の利用者設定（`Interface.Preferences`。帳簿に記録せず同期しない）に、この端末で使う利用者（既定の Actor）を持つ。
2. TUI の起動時、既定の Actor がパスキーを持っていれば、サインインの画面（QR とスマートフォンの進捗）を出す。CLI では `owl signin [<Actor>]`。
3. hasskey の `authenticateChallenge`（チャレンジ = SessionDigest）で本人確認し、`ActorSignedIn` を一つの Tx として記録する（端末が署名）。
4. 以後、その端末で作る Tx の主体は `SignedIn actor session` になる。セッションは端末のデータフォルダに置き（Actor ID・セッション ID・期限だけ。秘密は含まない）、TUI と CLI のどちらからも使う。
5. `owl signout`・TUI の終了の設定・期限切れでセッションは終わる。サインアウトは `ActorSignedOut` として記録する。期限切れは記録しない（期限そのものが記録に残っている）。

サインインできないとき（ネットワーク・Bluetooth・未対応の OS・利用者が飛ばした）は、理由を示して `Registered` のまま続ける。記帳は止めない。サインインを飛ばしたことを、サインインしたかのように見せない。

受信側の検証（`verifySession`。Quarantine の「承認」の段階）：

| 検証 | 失敗 |
| --- | --- |
| `ActorSignedIn` の Tx が、`SignedIn` の Tx の祖先にある | `E-ACT-009 SessionInvalid` |
| `SignedIn` の Tx の端末が、セッションの端末と同じ | `E-ACT-009 SessionInvalid` |
| `SignedIn` の Tx の祖先に、そのセッションの `ActorSignedOut` がない | `E-ACT-009 SessionInvalid` |
| `SignedIn` の Tx の `recordedAt` が、セッションの開始と期限の間にある | `E-ACT-009 SessionInvalid` |
| セッションの証拠が、SessionDigest に対して、セッションの Epoch で有効な利用者とパスキーで検証できる（6.25.4 と同じ検証） | `E-ACT-003 ApprovalInvalid` ほか |

- 記録日時は端末の時計であり、期限の判定は端末の申告に基づく（NFR-SEC-009）。サインインが示すのは「本人のパスキーがこの端末でセッションを始めた」ことまでで、セッション中の個々の記録を本人が行ったことは、端末の署名による申告である。表示もそのように区別する（AU6）。
- サインインは、重要な操作の承認（6.25.5）の代わりにならない。
- `ActorSignedIn`・`ActorSignedOut` は会計上の記録に触れないので、統合の競合（9.11.7 の MG1・MG2）にならない。

## 6.25.4. 承認の検証

```haskell
verifyApproval
  :: ActorRegistry -> Epoch -> RPId -> ApprovalDigest -> ActorId -> ActorApproval
  -> Either ActorError ApprovedBy
```

純粋関数で、hasskey の純粋な検証（`Hasskey` の `verifyEvidence`）を使う。次をすべて確かめる。

| 検証 | 失敗 |
| --- | --- |
| Tx の Epoch で、利用者が登録済みで停止していない | `E-ACT-004 UnknownActor`／`ActorRetired` |
| Tx の Epoch で、credential がその利用者のもので停止していない | `E-ACT-005 CredentialRevoked` |
| `clientDataJSON` が、RP ID と ApprovalDigest から作り直した client data と一致する | `E-ACT-003 ApprovalInvalid` |
| authData の RP ID のハッシュ・UP・UV | `E-ACT-003 ApprovalInvalid` |
| 署名が credential の公開鍵で検証できる（DER は厳密に解析する） | `E-ACT-003 ApprovalInvalid` |
| 操作が求める役割を、利用者が Tx の Epoch で持つ（6.25.5） | `E-ACT-006 ApproverNotPermitted` |

- 自端末で作る Tx は、確定の前に同じ関数で検証する。受信した Tx は Quarantine の「承認」の段階（9.11.6）で検証する。サインインの検証（6.25.3）も同じ段階で行う。
- 署名カウンターは記録するが判定に使わない（同期するパスキーは 0 のまま）。
- 承認の検証は、利用者が操作を承認したことを示す。記録の内容が正しいこと、電子署名法上の電子署名であることは示さない（FR-ACT-004、NFR-SEC-009）。

## 6.25.5. 本人確認を求める操作

`ApprovalRequired` のとき、次のコマンドの Tx は、表の権限がなければ確定できない（`requiredAuthority :: Command -> Authority`）。権限は Tx の Epoch の状態で判定する。

| コマンド | 権限 |
| --- | --- |
| `InvitePeer`・`AddPeer`・`ChangePeerRole`・`RevokePeer`（6.22） | Owner の承認 |
| `RegisterActor`・`ChangeActorRole`・`RetireActor`・`RevokeCredential`・`ChangeApprovalPolicy`・`InviteActor` | Owner の承認 |
| `AddCredential`（招待によらないパスキーの追加） | Owner の承認、または対象の利用者自身の既存のパスキーによる承認。加えて、足すパスキーの所有の証明 |
| `JoinActor`（招待による参加） | 招待（祖先にある未使用・期限内の `ActorInvited` と、その秘密）。加えて、足すパスキーの所有の証明 |
| `RecoverOwner` に付随する `ActorCredentialsReset`・`CredentialAdded` | Organization Root 鍵の署名（9.8.5）。加えて、足すパスキーの所有の証明 |
| `RotateDataKey`（9.8.4） | Owner |
| `ClosePeriod`・`ReopenPeriod`（6.11） | Owner, Member |
| 会計方針の変更（6.6） | Owner, Member |
| `Redact`（9.15） | Owner |
| `ResolveBranches`（9.11.7） | Owner, Member |

- 通常の記帳には求めない（FR-ACT-005、FR-DST-002）。
- `ApprovalOptional` のときも、パスキーの追加には次を求める（AU13）。利用者がまだパスキーを持たないなら、その利用者の最初のパスキーは端末の署名と所有の証明で足せる。すでにパスキーを持つ利用者に足すときは、`ApprovalRequired` と同じ権限（Owner の承認・本人の既存のパスキーによる承認・招待）を求める。端末を使えるだけの人が、他人のパスキーを足して後から締め出すことを防ぐ。
- `ApprovalOptional` のときも、利用者は任意の操作を承認できる（`owl ... --approve`）。
- 判断は `decide` の前のドメインサービス `ApprovalService.checkApproval` が行い、各集約の `decide` は承認を知らない。集約を迂回する経路がないよう、Tx を確定する唯一の入口（`Application.Command.Run`）で必ず呼ぶ。

## 6.25.6. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| AU1 | `ApprovalRequired` に変える時点で、パスキーを持つ有効な Owner が少なくとも一人いる | FR-ACT-005 |
| AU2 | `ApprovalRequired` の間、最後の Owner の最後の有効なパスキーを停止できない。最後の Owner を停止・降格できない | FR-ACT-002, FR-ACT-005 |
| AU3 | 承認は、その Tx の ApprovalDigest に対するものだけを受け付ける | FR-ACT-004 |
| AU4 | 承認は、Tx の Epoch で有効な利用者と credential でだけ受け付ける。停止の前の Epoch で作られ遅れて届いた Tx は受け入れる | FR-ACT-002, FR-ACT-004 |
| AU5 | `ApprovalRequired` のとき、6.25.5 のコマンドは求める役割の `Approved` でなければ確定しない。本人確認できないときに省かない | FR-ACT-005, NFR-SEC-016 |
| AU6 | 主体の種類を区別して表示し、下の段を上の段として表示しない（`Declared` < `Registered` < `SignedIn` < `Approved`） | FR-ACT-003 |
| AU7 | パスキーの登録の初期化（`ActorCredentialsReset`）は、Organization Root 鍵の署名による復旧（`RecoverOwner`、9.8.5）と同じ Tx でだけ行える | FR-ACT-007 |
| AU8 | 停止（利用者・パスキー）は取り消せない。同じパスキーを戻す場合は新しく登録する | FR-ACT-002 |
| AU9 | 招待は一回限りで期限を持つ。秘密のハッシュが一致し、未使用で期限内の招待でだけ参加できる。招待の対象と役割は招待した Owner が決め、参加する側は変えられない | FR-ACT-009 |
| AU10 | `SignedIn` は、同じ端末で始まり、祖先にあり、終わっておらず、期限内のセッションでだけ受け付ける。セッションの証拠はその開始の Epoch で有効な利用者とパスキーで検証できる | FR-ACT-010 |
| AU11 | サインインは承認の代わりにならない。6.25.5 の操作は `SignedIn` では確定しない | FR-ACT-005, FR-ACT-010 |
| AU12 | パスキーを足す Tx は、足すパスキーごとに所有の証明を持ち、それを同じ Tx の公開鍵で検証する。所有の証明は権限に数えず、パスキーは自分を登録する Tx を認可できない。権限は Tx の Epoch で有効な承認・招待・Organization Root 鍵の署名で示す | FR-ACT-002, FR-ACT-004 |
| AU13 | 方針によらず、すでにパスキーを持つ利用者へのパスキーの追加は、Owner の承認・本人の既存のパスキーによる承認・招待のどれかを求める | FR-ACT-002 |

## 6.25.7. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `RegisterActor` | `ActorRegistered`（Actor ID・表示名・役割） |
| `ChangeActorRole` | `ActorRoleChanged` |
| `RetireActor` | `ActorRetired`（理由） |
| `AddCredential` | `CredentialAdded`（credential ID・公開鍵・ラベル） |
| `RevokeCredential` | `CredentialRevoked`（理由） |
| `ChangeApprovalPolicy` | `ApprovalPolicyChanged` |
| `RecoverOwner`（6.22.5）に付随 | `ActorCredentialsReset`（対象の利用者。停止したパスキーの一覧） |
| `InviteActor` | `ActorInvited`（招待 ID・対象・秘密のハッシュ・期限。秘密そのものは含めない） |
| `JoinActor` | `ActorJoined`（招待 ID・招待の秘密）。同じ Tx に `ActorRegistered`（新しい利用者なら）と `CredentialAdded` |
| `SignIn` | `ActorSignedIn`（セッション ID・Actor・端末・開始・期限・証拠） |
| `SignOut` | `ActorSignedOut`（セッション ID） |

## 6.25.8. 登録の経路

利用者とパスキーの登録は、次の経路に限る。どの経路も、ブラウザ・専用アプリ・ドメイン・OWL の運営するサーバーを使わない。

### 最初の利用者（`owl init`）

帳簿を作る対話の最後で続けて行う。

1. 組織と帳簿を作る（`OrganizationCreated`。最初の端末を Owner にする、6.22）。復旧コードを表示する（9.8.5）。
2. 「あなたの名前」を尋ね、`RegisterActor`（Owner）を記録する。この端末の既定の Actor にする。
3. 「スマートフォンのパスキーを登録しますか」と尋ねる（推奨）。登録するなら、パスキーの登録（下記）を行い、そのままサインインする。
4. 「重要な操作に本人確認を求めますか」と尋ねる（推奨。`ApprovalRequired`）。オフラインでの締めなどが止まることを併せて示す。
5. 予備のパスキーを勧める。別のプラットフォームのスマートフォン（iPhone と Android など）にも登録しておけば、一方のアカウントを失っても止まらない。

飛ばした手順は `owl actor setup` で後から行える。飛ばしても記帳はでき、主体は `Registered` になる。

### パスキーの登録（共通の手順）

1. hasskey の `register`（makeCredential。ES256・discoverable・UV 必須）。ユーザーハンドルは Actor ID のバイト列、名前は Actor の表示名、RP ID は組織の RP ID（6.25.1）。
2. 続けて同じパスキーで、登録の Tx の ProofDigest に対する `authenticateChallenge` を行い、所有の証明（6.25.2）にする。登録したパスキーが実際に使えることも、確定の前にこれで確かめる（新しいスマートフォンでの確認は 2 回）。
3. 権限は別に示す（6.25.5）：
   - 利用者の最初のパスキー（`ApprovalOptional`）：端末の署名だけ。主体は `Registered`（その利用者）。
   - `ApprovalRequired`、またはすでにパスキーを持つ利用者に足すとき：既存のパスキーでの承認（Owner か本人。手元の別のスマートフォンでもう 1 回確認する）か、招待（下記）。
   - 最初の Owner の最初のパスキーを `owl init` で登録するときは、まだ `ApprovalOptional` なので端末の署名で足りる。続けて `ApprovalRequired` にする Tx は、足したばかりのパスキーで承認する（適用後の Epoch なので有効）。

### 招待による参加（別の人・別の端末・新しいスマートフォン）

家族や従業員が同じ端末を使う場合も、別の端末を使う場合も、既存の利用者が新しいスマートフォンを足す場合も、同じ招待の手順にする。

1. Owner が `owl actor invite <表示名> [--role member]`（新しい利用者）または `owl actor invite --passkey-for <Actor>`（既存の利用者のパスキーの追加）を実行する。`ActorInvited`（招待 ID・対象・秘密のハッシュ・期限）を記録する。`ApprovalRequired` なら、この Tx は Owner の承認を求める。
2. 一回限りの招待コード（組織 ID・招待 ID・招待の秘密・期限）を表示する。端末のペアリングの招待コード（6.22.4）と同じ形式・同じ扱いとし、ログ・設定ファイルに書かない。
3. 参加する人は、使う端末（同じ端末でも、ペアリング済みの別の端末でも）で `owl actor join <コード>` を実行し、自分のスマートフォンでパスキーの登録（上記）を行う。
4. `ActorJoined` を記録する：招待 ID・招待の秘密（ハッシュの照合に使う。使用済みになるので公開されてよい）・`ActorRegistered`（新しい利用者なら）・`CredentialAdded`・新しいパスキーの所有の証明。主体は参加した利用者の `Registered`（Tx の Epoch ではまだパスキーがないので、承認ではない）。権限は招待が示す。
5. 受信側は、招待が祖先にあり、秘密のハッシュが一致し、未使用で期限内であること（発行した端末と参加した端末の時計による申告）、招待の対象・役割と `ActorRegistered`・`CredentialAdded` が一致すること、所有の証明が同じ Tx の公開鍵で検証できることを確かめる。同じ招待を二つの系列で使った場合は、招待という同じ記録に触れるので統合の競合（MG1）になり、自動では統合しない。

別の端末で参加する場合、先に端末のペアリング（`owl peer invite`・`owl peer join`、6.22.4）を済ませる。端末の招待と利用者の招待は別のもので、一方で他方を兼ねない（端末と利用者は別の概念）。

### スマートフォンを替えた・失った

| 状況 | 手順 |
| --- | --- |
| 同じプラットフォームのアカウントで機種を替えた | 何もしない。パスキーはプラットフォームが同期する |
| 一台を失った（他のパスキーが残っている） | 残ったパスキーでサインインし、`owl actor passkey revoke` で失ったものを停止する（`ApprovalRequired` なら Owner の承認） |
| 利用者がすべてのパスキーを失った | 別の Owner が `owl actor invite --passkey-for <Actor>` で招待し直し、失ったものを停止する |
| 最後の Owner がすべてのパスキーを失った | 復旧コードによる復旧（`owl peer recover`）と同じ Tx で、その Owner のパスキーを初期化し（`ActorCredentialsReset`、AU7）、新しいパスキーを足す。権限は Organization Root 鍵の署名、新しいパスキーは所有の証明を持つ |

### 利用者が離れる

Owner が `owl actor retire <Actor> --reason` を記録する（`ApprovalRequired` なら Owner の承認）。過去の記録の主体は変わらない。その利用者のセッションは以後の Tx で無効になる（AU4）。

## 6.25.9. 照会

- `ActorView`：利用者・役割・パスキー（ラベル・登録した Epoch と Tx・停止）・方針・未使用の招待（期限）。
- `SessionView`：端末ごとのサインインの履歴（誰が・どの端末で・いつからいつまで）。`owl whoami` は、この端末の今の主体と種類・セッションの期限を示す。
- `ApprovalExplanation`：Tx ごとの主体の種類、承認した利用者とパスキー、検証の結果と検証した時刻、承認を求めた規則（6.25.5 の行）。`owl log` と説明系の照会（6.13）に主体の種類を必ず表示する。
- 過去の時点の利用者・パスキーは、その時点の Epoch で示す。現在停止しているパスキーによる過去の正当な承認を、無効だったかのように見せない。

## 6.25.10. 基盤（hasskey との境界）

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
| `StoredCredential`（`storedUserId` を含む） | 登録簿から作る。`storedUserId` には Actor ID のバイト列を入れる |

- 利用者の特定は credential ID から登録簿を引いて行う（`verifiedCredential`）。assertion が主張するユーザーハンドル（hasskey の `unauthenticatedUserId`）は署名の対象外で未認証なので、特定には使わない。`StoredCredential` の `storedUserId` に Actor ID のバイト列を入れておくと、主張が食い違う assertion は hasskey が `UnexpectedUserId` で拒否する。

## 6.25.11. テスト観点

- 承認の正常系：自端末で確定し、別の端末の Quarantine でも受け入れる。
- 異常系：別の Tx への承認の移し替え、Tx の 1 バイトの改変、client data の改変（challenge・origin・type）、RP ID の違う承認（別の組織）、UV のない承認、停止後の Epoch のパスキー・利用者、役割の足りない承認、未知の credential、DER の不正。
- 停止の前の Epoch で作られ遅れて届いた承認を受け入れる（AU4）。
- `ApprovalRequired` で、承認のない重要な操作を拒否し、通常の記帳を受け付ける（AU5）。本人確認ができない状況（基盤の失敗を注入）で、承認なしの確定に切り替わらない。
- AU1・AU2・AU7・AU8 の拒否。
- 主体の種類が区別して表示され、下の段が上の段として表示されない（AU6）。
- サインイン：別の端末の Tx・祖先にないセッション・サインアウト後・期限外・停止後のパスキーによるセッションを拒否する（AU10）。サインインだけで重要な操作が確定しない（AU11）。サインインできないときに `Registered` で記帳が続く。
- 招待：使用済み・期限切れ・秘密の不一致・二つの系列での二重使用（統合の競合になる）・参加する側による対象や役割の変更を拒否する（AU9）。
- 所有の証明（AU12）：同じ Tx の公開鍵で検証できない証明・別の Tx の証明・承認やサインインの証拠を所有の証明として出したもの（とその逆）・証明のないパスキーの追加を拒否する。新しいパスキーによる自分の登録 Tx の「承認」を、権限として受け付けない。足したパスキーで、適用後の Epoch の Tx を承認できる。
- AU13：`ApprovalOptional` で、すでにパスキーを持つ利用者に、権限なしでパスキーを足す Tx を拒否する。最初のパスキーは端末の署名で足せる。
- ベクタ：hasskey のテストと同じく、独立した実装（Node の OpenSSL）で作った assertion を使う。実機のスマートフォンを要するテストを `cabal test` に含めない。
