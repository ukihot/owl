# 廃止案: ブラウザ／Web 中継方式

> **廃止。現行設計として実装しない。** この案は、既存のブラウザと HTTPS 中継を前提に 1.0 要件を狭めていた。研究対象を既存製品の構成に合わせて変更しており、プロジェクト方針に合わないため [design.md](./design.md) と [research.md](./research.md) に置き換える。

---

# hasskey 1.0 設計（旧案）

**状態:** 設計案。実装前の相互運用性確認が必要
**確認日:** 2026-12-10
**対象:** Windows 11 上の Haskell CLI から、iPhone に登録された 1 件のパスキーでログインする

## 1. 目標と非目標

### 1.1 1.0 の合格条件

利用者が Windows 11 の CLI に表示された QR コードを iPhone のカメラで読み取り、iPhone のブラウザでパスキーと端末の本人確認を使う。iPhone から返った WebAuthn 認証応答を CLI が登録済み公開鍵で検証し、検証成功時だけローカルの CLI セッションを開始する。

初回の実機確認では、利用者 1 人・登録済み認証情報 1 件・iOS のパスキー 1 件でよい。動作確認に必要な初回登録経路は含めるが、複数キー管理、一般化されたアカウント管理、回復、失効管理、他 OS 対応は 1.0 の合格条件ではない。

### 1.2 対象外

- macOS、Linux、FreeBSD、Android の 1.0 対応
- CTAP / BLE / NFC / FIDO Hybrid Transport の CLI による直接実装
- iOS 専用アプリ、独自認証器、生体情報や秘密鍵の取得
- 認可、ロール、アプリケーションのセッション管理、クラウド ID 管理
- 完全オフラインの端末間認証
- WebAuthn の全拡張、attestation による機器保証、複数資格情報の UX

## 2. 調査から導いた設計判断

### D-1: iPhone のブラウザを WebAuthn クライアントにする

WebAuthn のパスキーは RP ID と Web Origin にスコープされ、ユーザーエージェントと認証器がそのスコープを強制する。iOS の通常のパスキーを、任意のネイティブ CLI が独自の RP ID で直接呼び出すことはできない。Apple のネイティブ AuthenticationServices API にもアプリと関連ドメインの構成が必要で、これは 1.0 の「専用アプリなし」とは異なる道である。

したがって iPhone の標準カメラから HTTPS の WebAuthn ページを開き、そのページが `navigator.credentials.get()` を呼ぶ。Windows 側は WebAuthn クライアントではなく、受信した assertion を検証する RP 側として扱う。Windows の `WebAuthNAuthenticatorGetAssertion` は Windows の認証器に assertion を要求する API なので、この iOS パスキー経路の公開鍵検証には使わない。

### D-2: QR を成立させる HTTPS RP と一時中継を 1.0 の前提にする

iPhone は Windows の CLI プロセス内にある assertion を直接参照できない。端末間で認証要求と結果を運ぶ HTTPS のエンドポイントが必要である。QR コードはそのページへの一回限りのリンクとし、CLI とブラウザの間は短命な中継セッションで結ぶ。

中継は認証成功を決めず、秘密鍵を扱わず、アカウントを管理しない。CLI は自分が作成して保持するチャレンジ・RP ID・Origin・公開鍵で assertion を検証する。中継の稼働は 1.0 の運用依存であり、「サーバー不要」という README の当初案は 1.0 には適用しない。中継の運営主体、費用、可用性は実装前に決める。

### D-3: QR フローは FIDO Hybrid Transport と呼ばない

この構成は「Windows のブラウザ WebAuthn 要求を iPhone が近接端末として処理する」FIDO Hybrid Transport ではない。iPhone が QR から RP の HTTPS ページを開き、そこで自分自身のパスキーを使う WebAuthn 認証である。距離・近接性の証明は得られない。近接性を保証すると説明してはならない。

## 3. 構成

```text
Windows 11
┌─────────────────────┐     WSS / HTTPS      ┌────────────────────────┐
│ Haskell CLI         │◀────────────────────▶│ hasskey RP / 一時中継  │
│                     │                       │ 固定 HTTPS Origin      │
│ ・乱数チャレンジ生成│                       │ ・静的 WebAuthn ページ │
│ ・QR 表示           │                       │ ・短命な一時データ     │
│ ・応答の完全検証    │                       └───────────▲────────────┘
└─────────────────────┘                                   │ HTTPS
                                                          │
                                                    QR を読み取る
                                                          │
                                                   ┌──────┴──────┐
                                                   │ iPhone      │
                                                   │ Safari      │
                                                   │ iCloud      │
                                                   │ Keychain    │
                                                   └─────────────┘
```

1.0 は RP ID と Origin を固定値として構成する。RP ID は運営者が管理するドメイン、Origin はその RP ID の HTTPS Origin とし、初期版では同一ホストを使う。ローカル IP、任意の Origin、HTTP、任意 RP ID を CLI の入力から選ばせない。

Windows の WebAuthn API は Windows Hello や外部認証器との通信機能を提供する。今回の必須経路は iOS のブラウザが作る assertion なので、CLI 内で使う暗号ライブラリによる WebAuthn 検証を行う。OS API を検証器として誤用しない。

## 4. 認証フロー

### 4.1 認証情報の初回登録

パスキーは先に対象 RP ID で登録されていなければならない。1.0 の実機試験では、CLI の登録要求が QR で同じ HTTPS Origin の登録ページを開き、iOS が `navigator.credentials.create()` で鍵を作る最小経路を用意する。CLI は登録応答の `clientDataJSON` の type / challenge / Origin、attestation object 内の RP ID hash / UP / UV、Credential ID と COSE 公開鍵を検証し、資格情報をアプリケーションへ返す。attestation は `none` を要求し、特定端末の製造元・安全性を証明したとは扱わない。秘密鍵は iOS の認証器から出ない。

利用側アプリケーションが検証済み公開鍵情報を保管する。hasskey はアカウント台帳や資格情報の永続ストアを持たない。登録は既存資格情報を暗黙に置き換えない。登録の本人確認・アカウントへの追加承認は利用側アプリケーションの責務である。

### 4.2 ログイン

1. CLI は暗号学的乱数生成器で新規チャレンジを作り、認証要求を開始する。
2. CLI は推測困難な一回限りのフロー識別子を作り、中継へ短い有効期限付きで登録する。中継への接続は CLI から開始し、端末上に待受 Web サーバーを立てない。
3. CLI はフロー URL の QR を表示する。QR の URL は bearer capability とみなし、ログ・履歴・テレメトリに記録しない。
4. iPhone のカメラで QR を読み、HTTPS の固定 Origin を開く。ページはその RP ID と challenge を用い、登録済み Credential ID を `allowCredentials` に指定し、`userVerification: "required"` で `navigator.credentials.get()` を呼ぶ。
5. iOS が資格情報を選択し、端末で本人確認する。ブラウザは assertion を HTTPS で中継へ返す。
6. 中継は応答を CLI に転送するだけであり、成功フラグを付けない。CLI が assertion の生データを検証する。
7. すべての検証が成功した場合に限り、CLI は検証済みの主体を利用アプリケーションへ返す。失敗・拒否・期限切れ・通信切断ではログインしない。再試行は新しい challenge とフローで行う。

初期案ではフロー期限を数分以内とし、challenge は 32 byte 以上、フロー識別子は少なくとも 128 bit の CSPRNG 出力とする。正確な期限は実機 UX 試験で確定する。 challenge は CLI のプロセス内状態に保持し、再起動やタイムアウト後に再利用しない。

## 5. CLI における assertion 検証

検証器は未信頼入力として応答を扱い、失敗時に部分成功を返さない。少なくとも次をすべて確認する。

1. 登録済み資格情報に Credential ID が完全一致し、無効化されていない。
2. `clientDataJSON` の `type` が `webauthn.get`、challenge が現在の要求と一致し、Origin が構成済み HTTPS Origin と完全一致する。許可しない cross-origin / 埋め込み状況を拒否する。
3. `authenticatorData.rpIdHash` が構成済み RP ID の SHA-256 と一致する。
4. User Presence と User Verification の各フラグが立っている。
5. 公開鍵アルゴリズムが明示的に許可されたもの（初期案は ES256 / P-256）であり、署名が登録済み公開鍵で `authenticatorData || SHA-256(clientDataJSON の元バイト列)` に対して正しく検証される。challenge は `clientDataJSON` から base64url decode した値と CLI の元 challenge を比較する。JSON や CBOR を正規化・再シリアライズした値ではなく、仕様どおりの元バイト列を使う。
6. challenge が期限内かつ未使用である。成功・失敗・キャンセルの終端で challenge を消費し、同じ assertion / challenge の再利用を拒否する。
7. パース上限・長さ・整数範囲を確認し、未知の critical 構造や未対応アルゴリズムは拒否する。

署名カウンターはバックアップ可能なパスキーで増加しない場合があるため、ゼロまたは非増加だけで資格情報を拒否しない。不正の兆候として扱う場合も、単独で認証を成立させたり、同期型パスキーを誤って排除する要件にしたりしない。カウンター方針は 1.0 の実機確認後に決定する。

検証成功を表す公開 API の値は、検証器を経由せず利用側から構築できない型にする。Web ページや中継が返す `success`、ユーザー名、画面遷移だけではログインさせない。

## 6. 最小 API 案

正確な型名は実装時に確定する。初期利用側には、Credential 情報を渡して認証を一度実行する高水準 API を公開する。

```haskell
authenticate
    :: LoginConfig
    -> Credential
    -> IO (Either LoginError VerifiedPrincipal)
```

`VerifiedPrincipal` は認証に成功した資格情報と利用側が対応付けた主体を表す。結果型は認証証明や署名ではなく、CLI プロセス内で検証が成功した事実を表す。ユーザー管理、権限判断、長期セッション発行は呼び出し側の責任とする。

## 7. 信頼境界と脅威

| 脅威 | 1.0 の対策と限界 |
|---|---|
| 改ざん・別アカウント・別 Origin の応答 | CLI が challenge、Credential ID、Origin、RP ID hash、フラグ、署名を独立に検証する。 |
| リプレイ | 高エントロピーの一回限り challenge、期限、CLI 側での消費管理を用いる。中継の「未使用」表示だけは信頼しない。 |
| QR の盗撮・フロー URL の流出 | 短い期限・一回限り・十分な乱数を使い、URL をログに出さない。漏えいしたリンクの悪用可能性はゼロにならない。 |
| 悪意ある中継 | assertion を捏造できないが、認証要求・Credential ID・署名済み assertion 等のメタデータを観測し、妨害できる。中継への信頼をゼロとは説明しない。 |
| RP Origin の侵害 | Origin の配信コードは WebAuthn を呼べるため、重大な信頼点である。HTTPS、厳格な配信権限・CSP・依存固定・変更監査を運用要件とする。 |
| QR フィッシング / 利用者の誤認 | iPhone のアドレスバーで固定 RP ドメインを確認できる UX を用意する。端末の確認表示は近接性の証明ではない。 |
| iPhone / Windows / OS の侵害 | この設計の防御範囲外。認証器秘密鍵は iOS に保持し、hasskey は生体情報を受け取らない。 |
| iPhone 紛失・iCloud 利用不能 | 回復・失効は利用アプリケーション側の将来機能。1.0 が自動回復や安全な失効を提供すると主張しない。 |

HTTPS 中継は一時フローの最小情報だけを保持し、認証データを永続化しない。TTL 終了後にフローと assertion を削除し、本文・QR URL・challenge・Credential ID をアクセスログやエラー計測に出さない。運用中継のログでこれを保証できない場合は、デプロイを受け入れない。

## 8. 受入基準

| ID | 1.0 の判定 |
|---|---|
| P0-01 | Windows 11 の Haskell CLI が QR を表示し、iPhone の標準カメラから HTTPS の固定 RP Origin を開ける。 |
| P0-02 | iPhone の標準ブラウザで既登録の iOS パスキーを使い、User Verification 必須の assertion を生成できる。 |
| P0-03 | CLI が登録済み公開鍵で正しい署名を検証し、対応する主体についてだけログイン成功を返す。 |
| P0-04 | challenge、Origin、RP ID hash、Credential ID、署名、User Verification のいずれかを改変・不一致にした場合、ログインを拒否する。 |
| P0-05 | 同じ assertion の再送、期限切れ、拒否、キャンセル、リレー切断ではログインしない。再試行は新しいフローで行える。 |
| P0-06 | 初回登録に必要な公開鍵を、iOS で作成した資格情報から検証して利用側アプリケーションへ渡せる。 |

P0 は iOS / Windows 11 の実機を用いた一つの成功経路と、上記の負例の検証をもって合格とする。Android、他 OS、複数キー、同期カウンターの各ベンダー差は 1.0 の合格条件にしない。

## 9. 実装前の阻止条件

次を満たすまではプロトコル実装に進まず、方式を変える判断は設計レビューに戻す。

1. iOS の標準ブラウザで、選定した RP ID のパスキー登録・認証が可能であることを実機で確認する。
2. iPhone の QR 起動から固定 HTTPS Origin に到達し、応答を Windows CLI に返す中継方式を試作する。
3. iOS が返す実際の Credential ID、COSE 公開鍵、認証器データ、署名アルゴリズムを取得し、Haskell 実装で検証できることを確認する。
4. Origin、RP ID、User Verification、challenge の各負例を作り、全て CLI が拒否することを確認する。
5. RP Origin と中継の運営・保護・ログ方針を確定する。

WebAuthn のプロトコル処理と暗号処理は既存ライブラリを優先する。依存ライブラリのサポート状況を実コードとテストベクトルで確認する前に、特定の Haskell パッケージへの依存を決めない。

## 10. 根拠資料

一次資料を優先して確認した。WebAuthn の規範要件、Apple / Microsoft の各プラットフォーム API の適用範囲を確認するための資料であり、実機相互運用性を保証するものではない。

| 資料 | この設計で確認したこと |
|---|---|
| [W3C Web Authentication: An API for accessing Public Key Credentials (WebAuthn) Level 3](https://www.w3.org/TR/webauthn-3/) | 資格情報の Origin / RP スコープ、登録と認証の役割、WebAuthn API、RP 側の検証要件。特に §1、§5、§7 および §13。 |
| [Apple Developer: Supporting passkeys](https://developer.apple.com/documentation/authenticationservices/supporting-passkeys) | Apple の認証器が秘密鍵を保持すること、登録・assertion に RP identifier と challenge を使うこと、ネイティブ AuthenticationServices 利用時の associated domain 要件。 |
| [Microsoft Learn: webauthn.h](https://learn.microsoft.com/en-us/windows/win32/api/webauthn/) | Windows API が Windows Hello / 外部認証器との WebAuthn 操作を提供すること。 |
| [Microsoft Learn: WebAuthNAuthenticatorGetAssertion](https://learn.microsoft.com/en-us/windows/win32/api/webauthn/nf-webauthn-webauthnauthenticatorgetassertion) | この API は指定 RP ID の認証器に assertion 生成を要求するもので、受信 assertion の汎用 RP 検証 API ではないこと。 |
| [MDN: CredentialsContainer.get()](https://developer.mozilla.org/en-US/docs/Web/API/CredentialsContainer/get) | WebAuthn `get()` のブラウザ API の補足。規範根拠には W3C 仕様を用いる。 |

