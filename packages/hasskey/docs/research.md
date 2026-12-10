# hasskey 技術調査ノート

**調査日:** 2026-12-10
**目的:** ブラウザとアプリケーション固有 Web サーバーを前提にせず、Windows 11 CLI と iOS passkey を結ぶ標準経路を調べる
**注意:** 規格上の機能と、特定 OS / 認証器が実装・公開する機能は別である。下記は実機試験前の一次資料調査であり、相互運用成功の主張ではない。

## 1. 現時点で確認した根拠

### 1.1 CTAP 2.3 Proposed Standard

FIDO Alliance の最新版ダウンロード一覧は CTAP 2.3 Proposed Standard（2026-02-26）と CTAP 2.3.1 Working Draft（2026-05-29）を掲載している。CTAP 2.3 は authenticator API、canonical CBOR encoding、transport-specific binding を規定し、WebAuthn の browser API だけでなく native app の client platform API もプロトコル構成に含める。従って「Haskell に既存クライアントがない」は新規実装の技術的障害ではない。

ただし、CTAP BLE が仕様化されていることから、iOS の iCloud Keychain が一般の Windows プロセスに CTAP BLE authenticator として公開されるとは推論できない。認証器役の OS 実装と利用可能な API を実験で確認する。

### 1.2 PXP 1.0 Working Draft

2026-07-17 版の PXP は、旧称 CTAP Hybrid Transport として説明され、以下を明記している。

- QR は FIDO URI Scheme で起動できる。QR データは CBOR を所定の digit encoding で表現する。
- BLE advertisement を proximity proof に使い、channel negotiation で近接性確認と end-to-end encryption を行う。
- 実データ転送は tunnel service、または BLE / UWB などの local communication を選べる。
- PXP の目的は、camera を持つ phone の credential store と client platform を接続すること。

従って PXP はブラウザなしの native client を設計する具体的な候補である。ただし Working Draft であり、Apple が iOS の iCloud Keychain を PXP CMHD として外部アプリに公開しているという記述は確認できていない。仕様に手順が存在することと対象 OS がその役割を実装していることを分けて試験する。

### 1.3 QR payload と CTAP / PXP の仕様境界

QR map のフィールド定義は CTAP 2.3 Proposed Standard ではなく、PXP 1.0 Working Draft §5.3.1 にある PXP 拡張である。実装基準は分けて管理する。

| 項目 | 仕様上の根拠 | 実装 |
|---|---|---|
| CBOR の決定的な符号化規則 | CTAP 2.3 Proposed Standard の CBOR 要件 | definite-length の map / array / byte string、最短幅の unsigned integer、昇順の整数 map key |
| QR map keys 0–6、P-256 圧縮公開鍵、16-byte secret | PXP 1.0 Working Draft §5.3.1 | 実装済み。map key 4 は state-assisted 未対応のため省略 |
| key 5 の flow hint | PXP 1.0 Working Draft §5.3.1 | `MakeCredential` は text string `mc`、`GetAssertion` は text string `ga` |
| key 6 の channel 値 0 (WebSockets) / 1 (BLE) | PXP 1.0 Working Draft §5.3.1, §6.1.2 | caller が明示した非空 channel 集合を出力。宣言できるのはデータ転送を実装した channel だけで、現在は WebSockets のみ。BLE (L2CAP CoC) は未実装のため宣言を拒否する（`QRChannelNotImplemented BLEChannel`） |
| `FIDO:/` digit encoding | PXP 1.0 Working Draft §5.1 | CBOR bytes から URI text まで接続済み |

したがって QR map schema や channel 値を CTAP 2.3 の必須機能とは扱わない。PXP WD が改訂された場合は schema 差分を調べ、仕様版と実機相互運用結果を更新する。

key 5 の型は資料間で矛盾する。PXP WD の Go サンプルは byte string として書く一方、Chromium の `v2_handshake.cc` parser は `is_string()` を要求し、encoder は `RequestTypeToString()` の `"mc"` / `"ga"` を CBOR text string として格納する。既存実装との相互運用を優先し text string を採用した。両 flow の固定 CBOR vector を独立デコーダーで検査している。PXP WD のサンプルは Working Draft の矛盾として記録し、CTAP 2.3 の要件とは扱わない。

試作は暗号学的乱数で secret を作り、`crypton` の P-256 ECC key generation を用いる。PXP の当該鍵は ECDH 用で、ECDSA 署名用途ではない。`cborg` 0.2.10.0 は現在の GHC 9.14 / base 4.22 と依存制約が衝突したため、一般用途の CBOR library を不適合な bound で強制せず、この固定 QR map に限る小さな deterministic encoder を実装した。既知の全 byte vector と整数幅の境界 vector で出力を検査し、test-only の独立 CBOR decoder と Chromium が期待する text 型で比較する。これは汎用 CBOR parser / encoder ではない。

ターミナル向け QR symbol は、セルごとに前景・背景の両方を ANSI 256 色の固定値（16 = 黒、231 = 白。テーマで置き換えられない色立方体）で明示し、上半分ブロック `▀` で 2 モジュール行を 1 行に描く。端末の配色が明暗どちらでも同じ symbol になる。Windows のコンソールでは書き込みの間だけ VT 処理と UTF-8 コードページを有効にし、書き込み後に元へ戻す。VT 処理を有効にできないコンソールには読めない symbol を出さず `QRTerminalColorsUnavailable` を返す。テストは描画結果を module 行列へ解析し直し、元の symbol と一致することを確かめる。iOS / Android 標準カメラによる読み取りは未試験である。

### 1.3.1 BLE 広告の鍵導出と復号

PXP WD §5.4.1 は FIDO service UUID `0000fff9-0000-1000-8000-00805f9b34fb` と、20-byte service data の先頭16 bytesを AES-256-ECB で復号し末尾4 bytesを HMAC-SHA256 tag として検証する手順を規定する。20 bytes の後ろには advertisement suffix（`{transport_channel_identifier: channel_extra}` の CBOR map。BLE では `1: server PSM`）が付くことがあり、復号の対象外で HMAC にも含まれない。HKDF-SHA256 の IKM は QR secret、salt は省略値（SHA-256 の出力長分の0）、info は EID purpose `1` の32-bit little-endian `01 00 00 00`、出力は64 bytesである。先頭32 bytesを AES key、後半32 bytesを HMAC key とする。tag は候補の先頭16 bytesに対する HMAC の先頭4 bytesで、固定長に対して定時間比較する。認証に成功した後だけ復号し、flags byte が0であることを要求する。残りは10-byte connection nonce、3-byte routing ID、2-byte little-endian tunnel-domain ID。

**近接性の確認とデータ通信は別物である。** BLE 広告は QR を表示した端末の近くにスマートフォンがあることの確認と、routing ID・tunnel service・PSK の salt の受け渡しに使い、QR がどの data channel を宣言したかに関係なく受信・復号する。WebSocket だけを宣言したセッションでも広告を復号する（以前は BLE を宣言しないセッションで `BLEChannelNotAllowed` として拒否していたが、PXP の流れと矛盾するため削除した）。channel の許可（`qrSessionAllowsChannel`）はデータ転送の選択にだけ使う。復号結果 `BLEAdvertisement` は 16 bytes の平文（PSK の salt）と suffix の生のバイト列も保持する。suffix は認証されないので、将来 L2CAP で使う PSM は Noise handshake の成功で初めて信頼できる。

Haskell 実装は `crypton` の HKDF / HMAC / AES プリミティブを用い、公開 API は `QRSession` を受け取ることで secret accessor を公開しない。正常系・suffix・誤 tag・reserved flags・長さ不正を固定 vector で検証した。固定 BLE vector は Python 標準ライブラリの HMAC-SHA256 による HKDF と、.NET `System.Security.Cryptography` の AES-256-ECB / HMAC-SHA256 で独立生成し、実装の自己往復だけに依存していない。

Windows の受信は `BluetoothLEAdvertisementWatcher`（C++/WinRT）で行い、C++ の責務は OS API からの service data と送信元（Bluetooth address と address type）の取り出しに限る。UUID の照合以外の判断と PXP の処理はすべて Haskell が行う。

- **所有権**：service data は Haskell が確保した 256 bytes のバッファーへ C++ がコピーする（1 つの AD structure の service data は 16-bit UUID の後で最大 252 bytes）。スマートフォンは UUID `0000fff9-…` を 16-bit UUID `0xFFF9`（AD type 0x16）として広告する（128-bit UUID と 20 bytes は legacy advertisement の 31 bytes に収まらない）ため、0x16 と 0x21 の両方を受け付ける。言語の境界をまたいで所有権が移るメモリはなく、`hasskey_ble_free` は削除した。scanner の作成と破棄は `mask` の中で行い、非同期例外でハンドルが漏れたり join が飛ばされたりしない。
- **購読解除とスレッド安全性**：WinRT のコールバックは `ScannerState` を `shared_ptr` で保持する。イベントの購読を解除した後に実行中のコールバックが残っていても、状態を解放済みメモリとして触らない。watcher は apartment の終了前に解放する。待ち行列が満杯のときは最も古い候補を捨てる（近くの端末が広告を大量に送って scan を止めることを防ぐ）。
- **後始末の失敗**：`hasskey_ble_scanner_destroy`（停止・join・解放）の HRESULT が失敗なら、例外ではなく `BLEScannerCleanupFailed hresult 元の失敗` を返す。見つけた広告は捨てる（fail closed）。join に失敗したハンドルは使用中の可能性があるので解放せず漏らす。非同期例外のときは後始末をしてから元の例外を投げ直す。
- **ビルド**：GHC 同梱の MinGW clang で SDK の C++/WinRT ヘッダーを使うため、`-std=c++20 -fms-extensions` でコンパイルする。`/alternatename` の linker 指示は lld が処理する。SDK のパスは `Setup.hs` の `preBuild` で渡す（Cabal 3.14 以降は `preConf` の build info が C++ のコンパイルに届かない）。

実機 Bluetooth を使う scanner の試験は未実施である。

生成した session は QR secret と P-256 private key を process memory に保持する。URI 自体も secret を含む bearer payload であるため、ログ出力・永続化をしてはならない。Haskell runtime が保持する文字列・整数のゼロ化は保証されない。BLE data channel（L2CAP）、CTAP2、WebAuthn assertion 検証は未着手である。

### 1.3.2 WebSocket tunnel と Noise KNpsk0

PXP WD §6.1.1・§6.2 と、WD が参照コードに委ねている細部を Chromium（`device/fido/cable/noise.cc`・`v2_handshake.cc`・`fido_tunnel_device.cc`）で確かめて実装した。

| 項目 | 根拠 | 実装 |
|---|---|---|
| 鍵導出 | WD §5.4.1・§6.1.1・§6.2 | HKDF-SHA256、info は 32-bit LE の purpose。tunnel ID = HKDF(QR secret, salt なし, 2) の 16 bytes。PSK = HKDF(QR secret, salt = 広告の 16 bytes 平文, 3) の 32 bytes（WD の本文は「広告全体」と書くがコードは平文 16 bytes を渡す。コードと Chromium に合わせた） |
| tunnel service の domain | WD §6.1.1 | 0 = `cable.ua5v.com`、1 = `cable.auth.com`、2〜255 は未割当で拒否。256 以上は SHA-256(`"caBLEv2 tunnel server domain"` ‖ LE16 ‖ 0) の先頭 8 bytes（LE）から TLD 2 bit と base32 のラベルを作る |
| 接続先 | WD §6.1.1 | `wss://<domain>/cable/connect/<routing ID の小文字 hex>/<tunnel ID の小文字 hex>`、subprotocol `fido.cable`、binary frame だけ |
| subprotocol の確認 | WD §6.1.1 | `websockets` は応答ヘッダーを公開しないため、upgrade 中に読んだバイト列を保持して `Sec-WebSocket-Protocol` がちょうど `fido.cable` であることを確かめ、違えば `TunnelSubprotocolRejected` |
| TLS | WD（`wss://` のみ） | `crypton-connection` の既定（OS の証明書ストアで検証）。検証を無効にする設定は持たない |
| Noise | WD §6.2・Chromium | `Noise_KNpsk0_P256_AESGCM_SHA256`、client platform が initiator。prologue 1 byte `01`、QR の鍵を非圧縮 X9.62（65 bytes）で MixHash、MixKeyAndHash(PSK)、ephemeral を MixHash・MixKey、空 payload を EncryptAndHash。応答は 65 + 16 bytes ちょうどで、ee と se を MixKey し、復号した payload は空でなければ拒否 |
| handshake の AEAD nonce | Chromium `noise.cc` | 先頭 4 bytes が big-endian の counter、残り 8 bytes が 0（WD に記述なし） |
| Split | Chromium `v2_handshake.cc` | initiator は HKDF2(ck, 空) の 1 番目を書き込み、2 番目を読み込みに使う（WD に記述なし） |
| メッセージ | WD §6.2 | nonce は 8 bytes の 0 ＋ big-endian の 32-bit counter、AAD は空、32 bytes 単位の padding（末尾 1 byte に padding の長さ）。counter は 2^24 − 1 で打ち切る |
| 最初のメッセージ | WD §6.2・Chromium | スマートフォンからの post-handshake message は型 byte のない CBOR map（key 1 が getInfo）。以降のメッセージは先頭 1 byte が型（0 shutdown、1 CTAP、2 update、3 JSON） |

ECDH は `crypton` の `Crypto.PubKey.ECC.P256`（C 実装、共有値は x 座標）を使う。ephemeral 鍵は引数で受け取る純粋な関数にして、固定の鍵で検査できるようにした。テストのベクトルは Node（OpenSSL）で Chromium の responder（`RespondToHandshake`）を独立に書いて作った：initial message・応答・handshake hash・post-handshake message の復号・desktop からのメッセージの暗号文・PSK・tunnel ID・各 TLD の domain。異常系として、改ざんした応答・長さ違い・曲線外の点・圧縮形式の点・異なる PSK・31 bytes の PSK・再送・改ざんしたメッセージ・自分の方向の暗号文を拒否することを確かめる。変異テスト（鍵の方向の入れ替え、prologue、nonce の形、se の鍵、counter の上限、suffix、TLD、BLE の宣言、色、奇数行）はすべて検出された。

依存：`tls` は `serialise` → `cborg` に依存し、両者の上限が base 4.22・time 1.15（GHC 9.14）より前で止まっている。`cabal.project` の `allow-newer` でこの上限だけを外し、GHC 9.14 でのビルドを確認した。Hackage で上限が改訂されたら外す。

**実機の結果（2026-12-10、Windows 11 と iPhone）：** 当時の診断用デモ（`--connect`、1.0 で削除）で、iPhone の標準カメラが QR を読み取り、Windows が iPhone の BLE 広告（16-bit UUID `0xFFF9`）を受信・復号し、標準 tunnel 経由の Noise KNpsk0 handshake が成立して、post-handshake message（111 bytes）を復号できた。その後の終了処理で、`tls` / `websockets` が使う `registerDelay` が threaded RTS を要求して例外になったため、実行ファイルとテストを `-threaded` でビルドし、接続を閉じる処理の失敗も値として扱うようにした。CTAP2 の要求はまだ送っていない。HTTP のリダイレクト（WD は追従を要求）には未対応で、リダイレクトの応答は接続の失敗になる。

### 1.3.3 ドメインを要求しない RP ID と CTAP2

**必須要件：** Hackage 公開後も、利用者にも利用アプリケーションの開発者にもドメインの取得を要求しない。DNS 登録、Web サーバー、中央の登録機関、hasskey 独自のクラウドサービスを必要としない。

| 項目 | 方針 |
|---|---|
| ローカル認証領域の RP ID | `<application>.<uuid>.hasskey.invalid`（`Hasskey.Realm`）。`.invalid` は RFC 2606・RFC 6761 §6.4 の予約で、誰も所有できず名前解決もされない |
| UUID | 論理的な認証領域の初期化時に version 4 で一度だけ生成し、ファイルに保存する（`loadOrCreateRealm`）。以後は読み込むだけで、実行ごと・PC ごとに作り直さない。別の PC では同じ RP ID を `parseRealmRPId` で読み込んで同じ領域を使う。読めないファイルは上書きせず、別アプリの領域はエラー |
| アプリケーション名 | 小文字の DNS ラベル 1 つ（1〜63 文字、英小文字・数字・ハイフン、両端はハイフン以外） |
| 試験用 | `hasskey.test`（`hasskeyTestRPId`）。`.test` も RFC 2606 の予約 |
| 第三者の RP ID | `thirdPartyRPId` で明示したときだけ使う。既定の動作にしない |
| 一意性と真正性 | UUID は RP ID を一意にするだけで、アプリケーションの真正性は示さない。RP ID を知っているローカルのプログラムは、同じ RP ID で assertion を要求できる（スマートフォンでの利用者の承認は必要）。真正性が必要なら、別の仕組みで扱う |

CTAP2 は authenticatorMakeCredential（0x01、ES256・discoverable・UV）と authenticatorGetAssertion（0x02、UP・UV）を CTAP2 の正規 CBOR で送る（`Hasskey.CTAP`、CBOR は `cborg`）。tunnel 上では型 1 のメッセージとして送り、応答の先頭はステータス byte。応答は信頼せず、型・長さ・末尾の余りを検査する。検証（`Hasskey.WebAuthn`）は Haskell で行う：RP ID hash、UP、UV、credential ID、ES256 署名（`authenticatorData || clientDataHash`、DER は厳格に解析）。client data はブラウザがないため hasskey 独自の JSON（WebAuthn と同じ項目順、origin は `hasskey:<RP ID>`）で、そのハッシュが一回限りの challenge・儀式の種類・RP ID を束ねる。attestation は要求せず検証もしない。署名カウンターは同期型パスキーでは 0 のままなので、増加を要求しない。

テストのベクトルは Node（独立に書いた CBOR エンコーダーと OpenSSL の ECDSA）で作った：要求の正確なバイト列、登録応答（COSE 鍵）、assertion の署名、UV なしの応答。異常系として、別の RP ID・別の challenge・別の公開鍵・改ざんした署名・厳格でない DER・SEQUENCE 内の余分なバイト・別の credential・UV なし・EdDSA の鍵・曲線外の点・末尾の余りを拒否することを確かめる。変異テスト 12 件はすべて検出された（SEQUENCE 内の余分なバイトは最初に生き残ったため試験を追加した）。

**実機の試験：** iOS と Android のそれぞれで、`hasskey.test` と `hasskey-demo.<uuid>.hasskey.invalid` の両方について、登録（`hasskey-demo register [--rp=test]`）・認証と署名検証（`hasskey-demo authenticate [--rp=test]`）を行い、結果（成功、または CTAP のステータスと端末の表示）を下の表に記録する。

| 端末 | RP ID | 登録 | 認証・署名検証 |
|---|---|---|---|
| iPhone | `hasskey.test` | 成功（2026-12-10、Windows 11） | 成功（ES256 署名・RP ID・UP・UV を Haskell で検証） |
| iPhone | `hasskey-demo.<uuid>.hasskey.invalid` | 未実施 | 未実施 |
| Android | `hasskey.test` | 未実施 | 未実施 |
| Android | `hasskey-demo.<uuid>.hasskey.invalid` | 未実施 | 未実施 |

**認証器が予約ドメインを拒否した場合：** ドメイン取得不要という要件は維持する。まず、拒否がどこで起きたかを証拠で切り分ける（CTAP のステータス byte、端末の表示、OS のログ）。WebAuthn L3 は RP ID を「有効なドメイン文字列」とし、Origin との登録可能ドメインの照合はブラウザの責務である。CTAP は RP ID の形式を検査しない。したがって拒否があれば、それは OS の認証器の独自の方針であり、Public Suffix List・既知の TLD・予約名のどれを根拠にしているかを調べる。そのうえで、同じ要件を満たす別の形（他の予約名、IANA の TLD として委任されない名前など）を同じ試験表で比べる。拒否の根拠が確認できないまま、利用者にドメインを取らせる方式へ切り替えない。

### 1.4 WebAuthn

W3C WebAuthn は公開鍵 credential の登録と authentication assertion のモデル、RP 側の検証条件、client platform と authenticator の責任を定義する。ネイティブ RP はブラウザ JavaScript の `navigator.credentials` を呼ばずとも、client platform の相当 API を通じて同じ RP 機能を実装する設計が可能である。WebAuthn の Origin / RP ID binding はブラウザ client のセキュリティモデルであり、ネイティブクライアントの client-data 値は使用 API と仕様に沿って検証する。

### 1.5 Apple AuthenticationServices / Core Bluetooth

Apple の `ASAuthorizationPlatformPublicKeyCredentialProvider` は iCloud Keychain の公開鍵 credential を使う登録・assertion 要求をアプリまたはサービスへ提供し、RP identifier と challenge を受け取る。Apple の passkey ガイドはネイティブ AuthenticationServices の要求で `webcredentials` associated domain を要求している。これは iOS 上のネイティブアプリから passkey を使う可能性を示す一方、Windows CLI が当該 API を直接呼べることや、PXP/CTAP authenticator protocol が公開されていることは示さない。

Core Bluetooth は iOS アプリが BLE central / peripheral として周辺機器と通信する API を提供する。したがって BLE transport を iOS app で組むこと自体は調査対象になるが、Apple の passkey store に対する任意 CTAP/PXP message endpoint が存在する根拠にはならない。

### 1.6 Windows WebAuthn API

Microsoft の `WebAuthNAuthenticatorGetAssertion` は RP ID、client data、assertion options を受け取り、OS 認証器の assertion を返す Windows API である。これはネイティブ CLI の実験に使える公式入口である。一方、文書だけでは iOS cross-device flow が UI に含まれるか、iOS Credential Manager / PXP との相互運用がどの Windows build で可能か確定できない。Win32 呼び出しによる実機試験を行う。

## 2. 仮説・試験・判定記録

### 実装済みの限定的な試作

独立 Cabal パッケージに digit encoding / decoding、PXP QR map の Canonical CBOR 生成、P-256 ECDH key pair と16-byte QR secretの生成、channel指定、`FIDO:/` URI生成、配色に依存しないターミナル向け QR 描画、BLE service-data の鍵導出・認証・復号、Windows の BLE 広告受信、WebSocket tunnel、Noise KNpsk0 handshake と post-handshake のメッセージ暗号を実装した。既知の CBOR byte vector、独立 CBOR decode、整数幅の境界、URI round-trip property、不正入力拒否、外部実装で生成した BLE vector をパッケージテストで確認する。実機との tunnel 接続、BLE data channel（L2CAP）、CTAP2、WebAuthn assertion 検証、iPhone / Android カメラでの認識はまだ検証していない。従って PXP client や P0 end-to-end 認証の実証とは扱わない。

| ID | 仮説 | 試験 | 判定 / 状態 |
|---|---|---|---|
| EXP-01 | Windows 11 WebAuthn API が iOS に保存された RP 用 passkey を cross-device で使える。 | 小さな native harness から `WebAuthNAuthenticatorGetAssertion` を呼び、iPhone に登録済みの credential が UI に現れ、assertion が返るか記録する。browser と application-owned web server は起動しない。 | 未実施。実機・Windows build・登録済み credential が必要。 |
| EXP-02 | Haskell が Windows API から得た assertion を規格どおり独立検証できる。 | Windows API の返す raw fields を固定化した test vectors にし、Haskell verifier で成功・改変・別 RP・別 challenge を検査する。OS API の成功状態だけでは合格にしない。 | 未実施。 |
| EXP-03 | iOS passkey provider は専用アプリなしで OS 標準 CTAP/PXP client に応答できるか。 | Apple の公開 API / entitlement / associated-domain 要件と、iOS 実機の OS 標準 broker を調べる。CoreBluetooth による transport API の存在と、Keychain passkey がその上で CMHD として応答するかを別々に試験する。iOS 専用アプリを作る案は 1.0 の条件外。 | 未実施。Apple 公開資料は AuthenticationServices API を示すが、汎用 CTAP/PXP peer API は確認できていない。 |
| EXP-04 | PXP local BLE transport で Web サーバーや tunnel service を使わず Windows-iOS 間を接続できる。 | PXP WD の BLE proximity、key agreement、channel setup を版固定して試作し、相手方が passkey assertion を返すか別途確認する。単なる BLE 接続成功は合格にしない。 | QR payload と service-data の HKDF/HMAC/AES 復号は単体試験済み。Windows scanner は実装済み（実機未試験）。L2CAP CoC の data channel は未実装のため、QR では BLE を宣言しない。標準 tunnel 経由の暗号化通信（EXP-05）を先に成立させる。 |
| EXP-05 | PXP tunnel service を使う経路も「自前の Web サーバー不要」の条件と両立する。 | PXP WD の tunnel service 要件、サービス運用者・データ可視性・到達性を評価し、自前 Web サーバーや独自認証サーバーとの違いを threat model に記録する。 | 標準 tunnel service の利用は利用者合意により許容。tunnel と Noise KNpsk0 は実装し独立ベクトルで検査済み。iPhone 実機との暗号化通信の確立を確認（2026-12-10）。tunnel service が見るのは routing ID・tunnel ID・暗号文・接続時刻で、平文と鍵は見えない。実機との接続は未実施。 |
| EXP-06 | P0 を iOS の既存 passkey 1 件だけに限定しても再現可能な setup が作れる。 | 公開済みRPの passkeyを利用する試験と、自分が管理する RP ID への登録試験を分離する。Native registration が必要な場合の Apple entitlement / domain association を記録する。 | 未実施。登録条件を推測で決めない。 |

## 3. 次に行う試作の順番

1. Windows 11 の WebAuthn API の cross-device 経路を最小 harness で試す。利用者に browser や Web サーバーを要求せず、実際に iPhone で成功するか確認する。
2. §1.3.3 の試験表の残り（iPhone の realm 形式、Android の両形式）を埋める。予約ドメインが拒否されたら §1.3.3 の手順で根拠を調べる。BLE の data channel（L2CAP）は標準 tunnel での成功の後に行う。
3. 同時に Haskell 側の純粋な WebAuthn assertion verifier の境界とテストデータ形式を定義する。署名検証は実際の COSE public key と authenticator/client data に対して行い、API の成功コードに依存しない。
4. Windows API が cross-device を提供しなければ、PXP と直接 CTAP/BLE のどちらを iOS passkey provider が受け付けるかを実機で試す。規格の存在だけで採用しない。
5. iOS 専用アプリは 1.0 では作らない。ある公開 API がアプリを要求する場合、OS credential-manager broker / PXP 等の別経路を試す。許容条件を満たす経路が見つからなければ、試した API・OS build・規格上の根拠と blocker を記録して設計レビューに戻す。ブラウザ／アプリ固有 Web サーバー案へ黙って切り替えない。
6. 成功経路を確認した後に、Haskell に不足する protocol code を実装し、単体・fixture・端末間の再現可能テストと package metadata を完成させる。

## 4. 参照資料

参照状態は上記確認日時点。実装開始時に再確認し、特に Working Draft は更新差分を確認する。

| 資料 | 状態・利用目的 |
|---|---|
| [FIDO Alliance: Download Authentication Specifications](https://fidoalliance.org/specifications/download/) | CTAP 2.3 Proposed Standard、CTAP 2.3.1 Working Draft、PXP 1.0 Working Draft の現在の公開状態とリンクを確認。 |
| [FIDO CTAP 2.3 Proposed Standard (2026-02-26)](https://fidoalliance.org/specs/fido-v2.3-ps-20260226/fido-client-to-authenticator-protocol-v2.3-ps-20260226.html) | CTAP2 protocol structure、native client platform の位置付け、CBOR と USB/NFC/BLE transport を確認。 |
| [FIDO Proximity Exchange Protocol 1.0 Working Draft (2026-07-17)](https://fidoalliance.org/specs/hybrid/proximity-exchange-protocol-v1.0-wd-20260717.html) | Browserless native client 候補となる QR 起動、BLE proximity、encrypted channel、tunnel/local channel、HKDF/HMAC/AES advertisement 処理を確認。 |
| [Chromium `device/fido/cable/v2_handshake.cc`](https://chromium.googlesource.com/chromium/src/+/main/device/fido/cable/v2_handshake.cc) | QR key 5 を CBOR text string として parse / encode する既存実装との互換性、handshake の initiator・Split の向き・tunnel domain の復号・接続 URL を確認。 |
| [Chromium `device/fido/cable/noise.cc`](https://chromium.googlesource.com/chromium/src/+/main/device/fido/cable/noise.cc) | プロトコル名、MixHash / MixKey / MixKeyAndHash、handshake の nonce の形を確認。 |
| [Chromium `device/fido/cable/fido_tunnel_device.cc`](https://chromium.googlesource.com/chromium/src/+/main/device/fido/cable/fido_tunnel_device.cc) | post-handshake message が型 byte のない CBOR map であること、以降のメッセージの型 byte を確認。 |
| [webauthn-authenticator-rs](https://docs.rs/webauthn-authenticator-rs/) | Rust で QR 起点の Android / iOS 認証器との通信を実現した先行実装。実機相互運用の比較対象。 |
| [Chromium `device/fido/cable/v2_handshake_unittest.cc`](https://github.com/chromium/chromium/blob/main/device/fido/cable/v2_handshake_unittest.cc) | QR key 5 の text string vector と BLE EID 復号の期待動作を確認。 |
| [Hackage: simple-bluetooth 0.1.0.0](https://hackage-content.haskell.org/package/simple-bluetooth-0.1.0.0/docs/Network-Bluetooth-Adapter.html) | `discover` が BLE advertisement の service-data を返す API ではないことを確認。 |
| [Microsoft Learn: BluetoothLEAdvertisementWatcher](https://learn.microsoft.com/en-us/uwp/api/windows.devices.bluetooth.advertisement.bluetoothleadvertisementwatcher) | Windows のネイティブ BLE advertisement 受信 API と extended-advertisement 対応を確認。 |
| [W3C Web Authentication Level 3](https://www.w3.org/TR/webauthn-3/) | RP / client / authenticator の責務、credential scope、registration、assertion、RP 検証を確認。 |
| [Apple Developer: Supporting passkeys](https://developer.apple.com/documentation/authenticationservices/supporting-passkeys) | Apple passkey の秘密鍵保持、AuthenticationServices 登録・assertion の役割と associated domain 条件。 |
| [Apple Developer: ASAuthorizationPlatformPublicKeyCredentialProvider](https://developer.apple.com/documentation/authenticationservices/asauthorizationplatformpublickeycredentialprovider) | iCloud Keychain の公開鍵 credential を利用する native API と RP identifier / challenge の入口。 |
| [Apple Developer: Core Bluetooth](https://developer.apple.com/documentation/corebluetooth) | iOS app の BLE central/peripheral API の範囲。passkey store が汎用 CTAP/PXP peer として公開される根拠ではない。 |
| [Microsoft Learn: WebAuthNAuthenticatorGetAssertion](https://learn.microsoft.com/en-us/windows/win32/api/webauthn/nf-webauthn-webauthnauthenticatorgetassertion) | Windows native WebAuthn assertion 呼び出しの引数と戻り値。iOS cross-device 対応は実機確認事項。 |
