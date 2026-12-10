# hasskey 1.0 研究・設計方針

**状態:** 技術仮説を検証中。認証経路は未確定
**確認日:** 2026-12-10
**対象:** Windows 11 の Haskell CLI が iOS のパスキーでログインし、CLI 側で登録済み公開鍵を検証する

## 1. 目的と制約

本プロジェクトは、Haskell エコシステムに不足しているネイティブなパスキー認証基盤を研究・実装する。既存 Haskell ライブラリの有無は開発開始や実現可能性の判断条件にしない。他言語の実装は規格理解・設計比較・相互運用性試験のために調査するが、他言語の認証ライブラリを呼ぶだけのラッパーを成果としない。

### 1.1 1.0 の最小合格条件

- Haskell 製 CLI が Windows 11 で動く。
- iOS のパスキーで利用者が認証できる。
- CLI が受け取った assertion を、登録済み公開鍵および現在の要求に照らして検証する。
- 成功時だけ CLI が認証済み主体を返し、失敗・拒否・中断・タイムアウトでは認証しない。
- ブラウザとアプリケーション固有の Web サーバーを必須にしない。
- iOS 専用アプリを必要としない。標準仕様で定義された tunnel service は利用候補として許容する。
- 少なくとも 1 件の既登録 iOS パスキーでエンドツーエンド動作を実証する。資格情報の新規登録・複数キー管理は、最初のログイン実証に不可欠な範囲を除き 1.0 の必須にしない。

上記は受入目標であり、現時点で iOS の認証器 API が Haskell CLI から直接利用可能だと断定するものではない。

### 1.2 将来の基盤目標

パッケージの設計は Windows 専用の実装に閉じず、macOS・Linux・FreeBSD 等で同じ認証 API を使えるクロスプラットフォーム基盤を目指す。初期リリースでは Windows 11 の認証器接続経路に集中し、他 OS のプロトコル実装・トランスポートは後続に分けてよい。

## 2. 設計原則

1. WebAuthn、CTAP、PXP、OS API の仕様・通信・暗号学的な役割から設計する。特定ライブラリの API に要件を合わせない。
2. 必要なプロトコル部品が存在しなければ、公開仕様に従い Haskell で実装する。
3. プロトコルの状態機械、符号化・復号、署名検証、RP 検証は Haskell のテスト可能な責務として持つ。OS API は BLE/認証器アクセスの境界として使う場合でも、その呼出しに全機能を委ねない。
4. TLS、乱数、ハッシュ、署名など確立済みの暗号プリミティブは、安全な既存実装を利用する。新規暗号方式・独自認証規格は作らない。
5. 不明点は「未検証」とする。実現可能性は試作結果、規格の明文、または具体的な技術制約で判断する。
6. ブラウザ、独自の RP Web サーバー、中央認証サーバーを前提に置かない。規格が任意のトンネルサービスを定義・利用する場合は、そのサービスがアプリケーション固有の Web サーバーや認証主体と同じものかを区別して評価する。

## 3. 現時点での仮説と候補経路

### H1: Windows のネイティブ WebAuthn API が iOS とのクロスデバイス認証を媒介できる

Windows 11 の `WebAuthNAuthenticatorGetAssertion` に RP 情報・challenge・資格情報条件を渡し、OS の認証 UI が QR / BLE 等で iPhone のパスキーを使える可能性がある。Microsoft の API 文書は assertion 生成の呼出し契約を示すが、iOS のクロスデバイス UI と相互運用性までは保証しない。

**成立しても**、hasskey の成果は Win32 API の単純ラッパーではない。Haskell が challenge、credential model、client/authenticator data の検証、署名検証、RP のセキュリティ方針とエラーを実装・所有する。OS API は認証器との接続に限定する。

### H2: CTAP と BLE を Haskell のネイティブクライアントとして実装できる

CTAP 2.3 はクライアントプラットフォームと認証器のプロトコルであり、CTAP2 の CBOR とトランスポートバインディングが仕様化されている。仕様があることは、iOS の iCloud Keychain が任意の Windows CLI に CTAP over BLE 認証器として公開されることを意味しない。iOS 側が実際に広告・接続・認証要求を受け付けるか、資格情報プロバイダーとの関係を調べる。

### H3: PXP（旧 CTAP Hybrid Transport）のネイティブ経路を実装できる

確認した PXP 1.0 Working Draft は、QR 起動、BLE 広告による近接性確認、暗号化チャネル確立、CTAP2 等のメッセージ転送を扱う。転送チャネルはトンネルサービスまたはローカル通信を取り得る。これはブラウザやアプリ独自の RP Web サーバーを当然の前提にしない有力候補である。一方で、文書は Working Draft であり、Apple の iOS 資格情報プロバイダーが任意アプリまたは PXP クライアントから利用できることは確認できていない。

### H4: iOS の OS 標準 credential manager が専用アプリなしで native client に応答できる

Apple はアプリ／サービス向けに `ASAuthorizationPlatformPublicKeyCredentialProvider` を公開し、RP identifier と challenge を使う登録・assertion API を提供している。一方、公開資料では Windows の CLI から直接呼べる API や、一般の PXP / CTAP client に対する iCloud Keychain の authenticator endpoint は確認できていない。1.0 では iOS 専用アプリを採用しない。Windows / iOS の OS 標準 broker や規格準拠の credential manager が専用アプリなしで応答できるかを実験する。Apple の公開 API がアプリを必須とするだけで「技術的に不可能」とは結論せず、利用可能な OS 統合経路を調べる。

### 候補の比較（未決定）

| 候補 | ブラウザ | アプリ固有 Web サーバー | Haskell が実装すべき中核 | 主な未検証点 |
|---|---:|---:|---|---|
| Windows WebAuthn API を認証器境界として利用 | 不要 | 不要 | RP 検証、challenge、credential 管理、暗号検証、Haskell API | Windows UI が iOS パスキーを実際に選択できるか |
| CTAP2 + BLE を直接実装 | 不要 | 不要 | CTAP 状態機械、CBOR、BLE framing、RP 検証 | iOS パスキーが CTAP BLE peer として公開されるか |
| PXP + CTAP2 を実装 | 不要 | 不要 | PXP channel、CTAP、RP 検証。BLE は OS 境界 | iOS CMHD の実装/API、WD の変更、tunnel / local transport の条件 |
| OS 標準 credential manager / PXP broker | 不要 | 不要。標準 tunnel service は許容 | Haskell RP verifier と、必要なら PXP/CTAP client | iOS が専用アプリなしで CMHD として応答できるか |

候補は規格上の記述だけで選ばず、実機試験の結果で絞る。Windows API の成功は Haskell 側の RP 検証を省略する根拠にならない。PXP が Working Draft の間は、採用時に仕様版を固定し、相互運用テストで適合範囲を明示する。

### QR payload prototype status

`Hasskey.PXP.QR` は PXP 1.0 WD §5.3.1 の QR map を Canonical CBOR に符号化し、P-256 ECDH key pair・16-byte QR secret・明示した transport list を含む `FIDO:/` URI payload を生成する。key 5 は Chromium との相互運用性を優先して text string (`mc` / `ga`) を使い、PXP Go sample の byte-string 例との矛盾を調査記録に残す。key 4 は state-assisted transaction を実装していないため出力しない。ターミナル向け QR symbol の描画は実装済みだが、標準カメラによる認識は未試験である。BLE 広告は近接性の確認として、宣言した data channel に関係なく受信・復号する（Windows の受信は C++/WinRT の OS アダプター、処理は Haskell）。data channel は WebSocket tunnel を実装し、Noise KNpsk0 の handshake と post-handshake のメッセージ暗号まで Haskell で行う。BLE の data channel（L2CAP CoC）は未実装のため QR で宣言しない。CTAP2 の makeCredential / getAssertion を tunnel の上で送り、ES256 の署名を Haskell で検証する。RP ID は既定でドメインを要求しない `<application>.<uuid>.hasskey.invalid`（UUID は初期化時に一度だけ作って保存する）で、第三者の RP ID は明示したときだけ使う。利用者にも開発者にもドメインの取得を要求しないことを必須要件とする（[research.md](./research.md) §1.3.3）。CTAP 2.3 PS の CBOR 要件と PXP Working Draft 固有要件の差分は [research.md](./research.md) で管理する。

## 4. 1.0 の論理構成（プロトコル確定後に具体化）

```text
Haskell CLI / hasskey package
  ├─ RP 要求: RP ID、challenge、Credential ID、User Verification policy
  ├─ native transport client: CTAP / PXP / Windows WebAuthn API の実験で決定
  ├─ Haskell verifier: clientDataJSON、authenticatorData、公開鍵署名、再送防止
  └─ VerifiedPrincipal: 成功時にのみ生成
           ⇅
Windows 11 の OS API / BLE backend
           ⇅ QR + BLE / local channel (candidate; implementation TBD)
iOS credential provider / iCloud Keychain
```

シーケンスの共通要件:

PXP の標準 tunnel service は利用候補として許容する。アプリケーション固有の Web サーバー、認証判断サービス、ユーザーアカウント保管庫は導入しない。tunnel service が規格上必要な場合は、暗号化されたプロトコル転送の責務に限定し、運営者が見られるメタデータと可用性を脅威分析に含める。local BLE が仕様上・実機上成立する場合はそちらも比較する。

1. Haskell で CSPRNG による一回限りの challenge を生成し、プロセス内で期限・消費状態を管理する。
2. RP ID・credential allow-list・`userVerification=required` 等の要求を構築して、選定した native transport client に渡す。
3. OS / authenticator が返した assertion は未信頼値として扱い、Haskell の検証器がすべての要件を検証する。
4. challenge、RP ID hash、Credential ID、User Presence / User Verification、公開鍵アルゴリズム、署名を照合する。署名対象は `authenticatorData || SHA-256(clientDataJSON の元バイト列)` とする。
5. 同期型 passkey で署名カウンターが常に増えると仮定しない。失敗・拒否・中断・期限切れ・検証不成立では `VerifiedPrincipal` を返さない。

WebAuthn RP ID とネイティブクライアントの client-data semantics はプラットフォーム API ごとに規格と試験ベクトルを調べる。ブラウザの Origin 検証をそのままネイティブ API の実装条件に流用しない。

## 5. 成果物と完了条件

最終成果は設計文書のみではなく、以下を含む独立した Hackage 公開可能 Cabal パッケージである。

- Haskell の公開 API とプロトコル実装。必要な Haskell 実装が存在しなければ自ら実装する。
- 複数の規格テストベクトル、異常系、リプレイ・改ざん・Origin/RP binding 検証の再現可能テスト。
- Windows 11 と iOS の実機による P0 相互運用試験手順と結果。
- OS ごとの transport adapter と Haskell verifier の責務境界。
- バージョン、依存、サポート対象、制約を明記した Hackage-ready package metadata / Haddock docs。
- 暗号プリミティブ依存の根拠、仕様版、既知の未解決点を記した設計・調査文書。

1.0 のリリース判定は、少なくとも 1 件の iOS パスキーを Windows 11 CLI で使った成功実証、改変・不一致・再送の拒否、および再現可能なテストが揃ったときに行う。未解決の iOS API / transport 制約があれば、仮説・試験・観測結果を記録し、代案を同じ基準で試す。調査だけで「不可能」と結論しない。
