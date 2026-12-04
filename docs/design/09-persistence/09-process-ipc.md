# 9.9. プロセス構成と IPC

## 9.9.1. プロセス

```
owl（Haskell。CLI）              コマンドごとに起動。記帳・照会・検証。正本へ直接書く（9.5）
owl serve（Haskell。常駐）       同期の間だけ動く。受信データの検証と昇格、統合、認証の署名、鍵の管理
  ⇅ IPC（Protocol Buffers・版付き）
hushway（Rust）       owl serve の子プロセス。QUIC・mDNS・Gossip・Anti-Entropy・転送・帯域制御、ファイル探索
```

- 利用者には単一の製品として見せる。`owl sync start` が `owl serve` を起動し、`owl serve` が hushway を子プロセスとして起動する。`owl sync stop` で両方を止める。
- **記帳は同期のプロセスに依存しない。** CLI は `owl serve` や hushway が動いていなくても、正本に直接書く（FR-DST-002、AC-090）。`owl serve` は自端末の Manifest の更新を検知して（ファイルの変更通知と定期的な確認）、新しい末端を他の端末に知らせる。
- `owl serve` と CLI の書込は、同じロック（9.5）で排他する。受信データの昇格も Tx の追加と同じ手順で行う。
- `owl serve` は同期の状態を `.owl/state/sync-status.json` に書き、`owl sync status` はそれを読む（端末ごとの接続状態・最終同期日時・未同期の件数・隔離中の件数、FR-SYN-009）。会計データの平文は書かない。
- hushway が異常終了したら、`owl serve` は記録を残して再起動を試みる（回数に上限を設ける）。再起動できなくても記帳は止めない。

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

- 形式：Protocol Buffers。パッケージに版を付ける（`owl.ipc.v1`）。メッセージは 4 バイトの長さを前置して送る。最大長を決め（オブジェクトは 16 MiB、原本は 1 MiB の区切り）、超えたら接続を切る。
- 経路：Unix では Unix Domain Socket、Windows では Named Pipe。
- ライブラリ：Rust は prost、Haskell は proto-lens を候補とし、Phase 7 で確定する。`.proto` は `proto/owl/ipc/v1/` に置き、両方のコードを同じ定義から生成する。

**接続の保護（NFR-SEC-012）**

1. `owl serve` が、自分だけが読み書きできるディレクトリ（`.owl/run/`、権限 0700。Windows では現在の利用者の SID だけを許す ACL）に、乱数の名前のソケットまたはパイプを作る。
2. 起動時に 256 ビットの一回限りのセッショントークンを作り、子プロセスの標準入力で渡す（コマンドライン引数・環境変数に置かない）。
3. 接続を受けたら、接続元のプロセス ID が起動した子プロセスと一致することを OS の機能で確かめる（Linux：`SO_PEERCRED`、macOS：`LOCAL_PEERPID`、Windows：`GetNamedPipeClientProcessId`）。次に、トークンを定数時間で比較する。
4. 接続は一つだけ受け付ける。二つ目以降の接続、トークンの不一致、プロセスの不一致は拒否して記録する。

## 9.9.4. 主なメッセージ

| 向き | メッセージ | 内容 |
| --- | --- | --- |
| owl → engine | `Start` | 待受の設定、Peer ID・組織 ID・帳簿 ID（識別子だけ）、許可する端末の一覧、帯域の上限 |
| owl → engine | `UpdatePeers` | 構成員の変更（追加・失効）の反映 |
| owl → engine | `Announce` | 新しい自端末の Manifest（暗号化済み）の通知 |
| owl → engine | `AuthProof` | チャネルバインディングへの署名（9.10.2） |
| owl → engine | `PeerVerdict` | 相手の証明の検証結果（受入・拒否と理由の種類） |
| owl → engine | `FetchOriginal` / `ServeOriginal` | 原本の取得の要求、原本の暗号文の区切り（9.11.8） |
| engine → owl | `AuthChallenge` | 接続ごとの Exporter の値と役割、相手が名乗る Peer ID |
| engine → owl | `PeerProof` | 相手から受け取った証明 |
| engine → owl | `Received` | Quarantine に置いたオブジェクトの ID・`ObjectHash`・送信元 |
| engine → owl | `ManifestAnnounced` | 他の端末の Manifest の更新の告知（告知を届けた接続・告知した端末・seq・`ObjectHash`）。同期の要否は owl が決める（9.11.2） |
| engine → owl | `OriginalRequested` | 他の端末からの原本の要求（許可は owl が判断する） |
| engine → owl | `PeerStatus` | 接続状態・到達性・転送の進捗 |
| engine → owl | `Telemetry` | 通信の様子（待受・接続・認証の成否・拒否したストリーム・告知の送受信・送受信の失敗の種類）。型の決まった値だけで、自由な文字列・Exporter の値・証明を含まない。揮発性で、owl が受け取りきれなければ engine が捨てる。owl は保存せず、画面の通信の表示に使う |

- 秘密鍵・包装を解いた鍵・平文の会計データを IPC に流さない。Exporter の値は認証の署名に必要なので IPC で渡すが、どちらのプロセスもログに出さず、保存しない（CR2）。
- IPC の受信データも信頼できない入力として扱い、長さ・型・版・識別子を検証する（NFR-SEC-014）。
