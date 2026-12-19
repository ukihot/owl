# 9.9. プロセス構成と IPC

## 9.9.1. プロセス

```
owl（Haskell。CLI）              コマンドごとに起動。記帳・照会・検証。正本へ直接書く（9.5）
owl serve（Haskell。常駐）       同期の間だけ動く。受信データの検証と昇格、統合、認証の署名、鍵の管理
owl（Haskell。TUI）              画面を開いている間、owl serve と同じく hushway を監督する
  ⇅ IPC（Protocol Buffers・版付き）
hushway（Rust）       常駐する owl の子プロセス。QUIC・mDNS・Gossip・Anti-Entropy・転送・帯域制御、ファイル探索
shittaka（Rust）      探索・類似検索の子プロセス（要件定義 8.31、DEC-041）。owl explore では一度答えたら終わり、
                      TUI では画面を開いている間（射影が変わるまで）動く。
                      最小限の検索用射影だけを受け取り、候補 ID・スコアだけを返す
```

- 利用者には単一の製品として見せる。`owl sync start` が `owl serve` を起動し、`owl serve` が hushway を子プロセスとして起動する。`owl sync stop` で両方を止める。TUI（引数なしの `owl`）は、画面を開いている間 hushway を子プロセスとして起動・監督し、画面を閉じると止める（`--offline` で起動しない。11.7.1）。
- hushway の起動・監督・IPC は基盤層（`Infrastructure.Engine`・`Infrastructure.Ipc.*`）が担う。画面（プレゼンテーション層）は hushway を知らず、起動の組み立て（`app/Main.hs`）が渡す通信の出来事（`Telemetry`）と停止の理由を表示するだけ。
- 端末の Peer ID は端末ごとに一度だけ作る UUIDv7 で、利用者のデータのフォルダ（`owl/device-id`）に置く。秘密ではない。読めなければ作り直さず、hushway を起動しない（他の端末から別の端末に見えるため）。
- **記帳は同期のプロセスに依存しない。** CLI は `owl serve` や hushway が動いていなくても、正本に直接書く（FR-DST-002、AC-090）。`owl serve` は自端末の Manifest の更新を検知して（ファイルの変更通知と定期的な確認）、新しい末端を他の端末に知らせる。
- 自端末の帳簿の更新の告知：hushway を監督している間、owl は帳簿を 2 秒ごとに確かめ、Tx が増えたら `Announce` を送る。Manifest（9.4）ができるまでは、告知の番号を Tx の数、`ObjectHash` を Tx の ID の集合の SHA-256 とする（追記だけなので番号は増える一方で、置き場所や保存の順によらない）。hushway は告知を覚えていないので、owl は最後の告知を覚えておき、hushway を起動し直したら送り直す。後から認証された端末には、hushway が知っている告知を送る。
- `owl serve` と CLI の書込は、同じロック（9.5）で排他する。受信データの昇格も Tx の追加と同じ手順で行う。
- 一つの帳簿で動く `owl serve` は一つだけ。動いている間は `.owl/run/serve.lock` の OS のロックを持ち続け、二つ目は「既に動いている」として断る。動いているかどうかは、PID や時刻ではなくこのロックで判断する（異常終了でも OS が解放するので、残骸を動いていると見誤らない）。
- `owl sync start` は、`owl serve` をこの端末の画面から切り離して起動し（標準入出力も引き継がない）、待受を確かめてから終わる。待受に至らなければ、`owl serve` が残した理由を示す。`owl sync stop` は停止の要求（`.owl/run/stop`）を置いて終わるのを待つだけで、プロセスを強制終了しない。`owl serve` を前面で動かしているときは Ctrl+C でも止まる。
- `owl serve` は同期の状態を `.owl/state/sync-status.json` に書き、`owl sync status` はそれを読む（端末ごとの接続状態・最終同期日時・未同期の件数・隔離中の件数、FR-SYN-009）。会計データの平文は書かない。状態は止まるときに消すので、動いていないのに状態が残っていれば、指示なしに終わったものとして最後の状態の時刻とともに示す。読めない状態を「問題なし」と見せない。最終同期日時と、未同期・隔離中の件数は、転送（9.11）を実装するまで「分からない」と示す。
- TUI と `owl serve` は同じアドレスで待ち受けるので、`owl serve` が動いている間に開いた TUI は、アドレスの使用中を通信の表示に示す（記帳はできる。TUI の側の通信が要らなければ `--offline`）。
- shittaka の起動と IPC は基盤層（`Infrastructure.Shittaka`・`Infrastructure.Ipc.Search`）が担い、検索用射影の作成と候補の照合は Query 層の純粋関数（`Query.ExploratorySearch`）、表示は Interface（`owl explore` と TUI の探索検索の画面）が担う。画面は shittaka と IPC を import せず、起動の組み立て（`app/Main.hs`）が探索の関数（`owl explore` には `exploreOnce`、TUI には `withSearch`）を渡す。shittaka が止まっても記帳と法定検索は止めない。
- shittaka は索引ごとに起動する。owl が口を作り（hushway と同じ `Infrastructure.Ipc.Pipe`：利用者だけの口・接続元の PID の照合・1 接続）、shittaka を起動して標準入力でセッショントークンを渡す。shittaka は `Hello`（版とトークン）を送り、owl は定数時間でトークンを比べてから、射影（`Document` の列）と送り終えた知らせ（`Seal`）を送る。shittaka は索引に加えた件数が 64 の倍数になるたびに `Progress` を、`Seal` を受けたら `Ready`（件数）を返す。owl は射影を別のスレッドで送り、送る間も `Progress` を読む（読まなければ双方の口が詰まる）。`Ready` の件数が送った件数と違えば使わない。その後 owl は `Query` を送り、shittaka は `Results`（識別子とスコア）か `Rejected`（理由だけ。入力の内容は含まない）を返す。`Seal` より前の `Query`、`Seal` より後の `Document`・`Seal` は `Rejected`（`Malformed`）とする。定義は `proto/owl/search/v1/search.proto`、符号化の例は同じフォルダの `vectors.txt` で、Rust と Haskell の両方のテストが同じ例を使う。
- 失敗は探索検索だけを使えなくし、理由を区別して示す：実行ファイルがない・起動できない（`SearchMissing`）、接続した相手・版・トークンが合わない（`SearchUntrusted`）、答える前に止まった（`SearchStopped`）、射影を拒否した（`SearchRejected`）。起動し直さない（次の `owl explore`、TUI では次に射影が変わったときに改めて起動する）。実行ファイルの場所は `OWL_SHITTAKA`、なければ owl と同じフォルダ。
- hushway が止まった・IPC の確認に失敗したら、owl は理由を示して起動し直す。待受まで至らない起動が続く間は 1 秒・2 秒・4 秒と間隔を延ばし、3 回で諦める（待受まで至れば数え直す）。実行ファイルがない・待受できない・端末の Peer ID を読めないときは、起動し直しても直らないので起動し直さない。どの場合も記帳は止めない。

## 9.9.2. 責務の分担

| 処理 | owl（Haskell） | hushway（Rust） |
| --- | --- | --- |
| 会計・税務・法定保存の判断 | ○ | 持たない |
| 暗号化・復号・署名・鍵の管理 | ○ | 使い捨ての TLS 鍵だけ |
| 受信データの検証と正本への昇格 | ○ | 持たない（Quarantine に置くだけ） |
| 統合 Tx の作成 | ○ | 持たない |
| Peer の発見（mDNS）・接続・帯域制御 | 許可する端末の一覧を渡す | ○ |
| オブジェクトの過不足の照合（Anti-Entropy）と転送 | 照合の対象の範囲を決める | ○（暗号化済みのオブジェクトの ID と `ObjectHash` だけを扱う） |
| Gossip（新しい Manifest の通知） | 通知を受けて同期の要否を決める | ○ |
| 原本の転送 | 要求の許可・原本の読出しと暗号化・受信後の復号と照合 | ○（暗号文の区切りの転送） |
| 保存先のファイル探索（P1） | 探索の要求と結果の判断 | ○（候補の列挙・ハッシュの計算） |

## 9.9.3. IPC

- 形式：Protocol Buffers。パッケージに版を付ける（`owl.ipc.v1`）。メッセージは 4 バイトの長さ（ビッグエンディアン）を前置して送る。最大長を決め（オブジェクトは 16 MiB、原本は 1 MiB の区切り）、超えたら本体を読まずに接続を切る。
- 経路：Unix では Unix Domain Socket を 1 本、Windows では向きごとに 1 本、計 2 本の Named Pipe（`<名前>-up`：hushway → owl、`<名前>-down`：owl → hushway）。同期の入出力では 1 本の口の読み書きが互いを待つため、向きを分ける。
- 定義：`proto/owl/ipc/v1/ipc.proto`。ビルドに protoc とコード生成を入れない。Rust は prost の derive で `.proto` と同じ構造体を書き、Haskell は符号化を手で書く（`Infrastructure.Ipc.Wire`・`Message`）。両者が定義どおりに符号化・読取りすることを、共通の符号化の例（`proto/owl/ipc/v1/vectors.txt`）で双方のテストが確かめる。
- 読取りは厳格にする：最短でない varint、未定義・未指定の列挙値、長さの合わない識別子（Peer ID は 16 バイト、Exporter の値とトークンは 32 バイト、証明は 1024 バイト以下、`ObjectHash` は 1〜64 バイト）、種類に必要な欄のない `Telemetry` を拒否する。黙って既定値で補わない。

**接続の保護（NFR-SEC-012）**

1. owl が、乱数の名前のソケットまたはパイプを作る。Unix では、この口だけのためのフォルダ `/tmp/owl-<UUIDv7>/` を権限 0700 で新しく作り、その中に置く。既にあれば使わずに諦める（先に作った相手の口に hushway を導かない）。帳簿のフォルダや `TMPDIR` に置かないのは、ソケットのパスの上限（macOS は 104 バイト、Linux は 108 バイト）を超えうるため。Windows では名前を `\\.\pipe\owl-<UUIDv7>` とし、現在の利用者の SID だけにアクセスを許す DACL（`D:P(A;;GA;;;<SID>)`）を付け、`FILE_FLAG_FIRST_PIPE_INSTANCE`・最大 1 インスタンス・`PIPE_REJECT_REMOTE_CLIENTS` で作る（先に同じ名前を作った相手のインスタンスにならず、自分のパイプに別のインスタンスを足させない）。
2. 起動時に 256 ビットの一回限りのセッショントークンを作り、子プロセスの標準入力の 1 行目（16 進 64 文字）で渡す（コマンドライン引数・環境変数に置かない）。子プロセスの引数は口の名前（`--pipe <名前>`）だけ。
3. 接続を受けたら、接続元のプロセス ID が起動した子プロセスと一致することを OS の機能で確かめる（Linux：`SO_PEERCRED`、macOS：`LOCAL_PEERPID`、Windows：`GetNamedPipeClientProcessId`）。子プロセスが接続せずに終わったとき、または 10 秒以内に接続がなければ、待つのをやめる（Windows では owl が自分で接続して待ちを解き、その接続も拒否する）。
4. hushway は最初に `Hello`（プロトコルの版とトークン）を送る。owl は版の一致を確かめ、トークンを定数時間で比較してから `Start` を送る。hushway は `Start` より前の指示と二つ目の `Start` を拒否する。
5. 接続は一つだけ受け付ける。Unix では、受け入れたらすぐに待受を閉じ、ソケットとフォルダを消す。二つ目以降の接続、トークンの不一致、プロセスの不一致は拒否する。拒否したら hushway を止め、理由（IPC の確認の失敗）を通信の表示に示す。

## 9.9.4. 主なメッセージ

| 向き | メッセージ | 内容 |
| --- | --- | --- |
| engine → owl | `Hello` | プロトコルの版とセッショントークン（9.9.3）。最初の一つだけ |
| owl → engine | `Start` | 待受の設定、Peer ID・組織 ID・帳簿 ID（識別子だけ）、許可する端末の一覧、帯域の上限 |
| owl → engine | `Connect` | 接続する相手のアドレス |
| owl → engine | `UpdatePeers` | 構成員の変更（追加・失効）の反映 |
| owl → engine | `Announce` | 新しい自端末の Manifest（暗号化済み）の通知 |
| owl → engine | `AuthProof` | チャネルバインディングへの署名（9.10.2） |
| owl → engine | `AuthDecline` | 証明を出さない（Organization・Membership に登録していない端末など）。engine はその接続を閉じる |
| owl → engine | `PeerVerdict` | 相手の証明の検証結果（受入・拒否と理由の種類） |
| owl → engine | `FetchOriginal` / `ServeOriginal` | 原本の取得の要求、原本の暗号文の区切り（9.11.8） |
| engine → owl | `StartFailed` | 待受を始められない理由の種類（アドレスの使用中・使えないアドレス・権限・TLS・その他） |
| engine → owl | `AuthChallenge` | 接続ごとの Exporter の値と役割、相手が名乗る Peer ID |
| engine → owl | `PeerProof` | 相手から受け取った証明 |
| engine → owl | `Authenticated` / `Closed` | 双方の証明が受け入れられた接続と相手の Peer ID、閉じた接続。owl は閉じた接続の Exporter の値を捨てる |
| engine → owl | `Received` | Quarantine に置いたオブジェクトの ID・`ObjectHash`・送信元 |
| engine → owl | `ManifestAnnounced` | 他の端末の Manifest の更新の告知（告知を届けた接続・告知した端末・seq・`ObjectHash`）。同期の要否は owl が決める（9.11.2） |
| engine → owl | `OriginalRequested` | 他の端末からの原本の要求（許可は owl が判断する） |
| engine → owl | `PeerStatus` | 接続状態・到達性・転送の進捗 |
| owl → engine | `ScanStorage` | 保存先フォルダの走査の要求（フォルダ、件数・深さ・全体ハッシュの大きさの上限、全体ハッシュを読むか）。hushway は候補の列挙とハッシュ計算だけを行い、判断は owl がする（6.21.5・9.12.5） |
| engine → owl | `ScanResult` | 走査の候補（相対パス・大きさ・部分ハッシュ・全体ハッシュ）の分割送信、飛ばした件数、打ち切りの有無、失敗の種類。owl は所在の形（絶対パス・上位への移動・区切り文字の混入）を厳しく検証する |
| engine → owl | `Telemetry` | 通信の様子（待受・接続・認証の成否・拒否したストリーム・告知の送受信・送受信の失敗の種類）。型の決まった値だけで、自由な文字列・Exporter の値・証明を含まない。揮発性で、owl が受け取りきれなければ engine が捨てる。owl は保存せず、画面の通信の表示に使う |

- 秘密鍵・包装を解いた鍵・平文の会計データを IPC に流さない。Exporter の値は認証の署名に必要なので IPC で渡すが、どちらのプロセスもログに出さず、保存しない（CR2）。
- IPC の受信データも信頼できない入力として扱い、長さ・型・版・識別子を検証する（NFR-SEC-014）。
