# 9. 永続化・暗号・同期

会計上の正本は Canonical Store である。署名付きで暗号化した保存オブジェクトと、署名付きの Manifest で構成する（DEC-007）。確定は、Canonical Store への原子的な保存によって成立する。Git は任意のバックアップ用アダプタで、正本・因果関係・同期・確定には使わない（DEC-024）。

| 節 | 内容 | 主な要件 |
| --- | --- | --- |
| [9.1. 正本の構成](01-layout.md) | 帳簿ディレクトリ、正本と端末ローカル領域の区別 | DEC-004, DEC-007, NFR-LOC-003 |
| [9.2. 保存オブジェクトと Envelope](02-object.md) | オブジェクトの種類、暗号化・署名の構造、正規化 JSON、ハッシュ | DR-050〜053 |
| [9.3. Tx と Tx DAG](03-tx-dag.md) | Tx の形式、親の集合、統合 Tx、決定論的な ID、Equivocation | DEC-008, DR-013 |
| [9.4. Manifest](04-manifest.md) | 署名付きの目録、末端の集合、巻き戻しの検出 | DR-051, FR-SYN-007 |
| [9.5. 書込手順](05-write.md) | ロック、原子的な保存、中断からの復旧 | NFR-REL-001〜004 |
| [9.6. 読込・検証・再生](06-read.md) | 復号、署名の検証、目録の照合、線形化と再生 | FR-VER-006, DR-043 |
| [9.7. 形式の版](07-format-version.md) | 帳簿・オブジェクト・Tx・イベントの版、アップキャスタ | DR-041〜043 |
| [9.8. 暗号と鍵](08-crypto.md) | 方式、鍵の階層と保管、鍵の配布、鍵の更新、復旧 | DEC-028, NFR-SEC-008, NFR-SEC-010 |
| [9.9. プロセス構成と IPC](09-process-ipc.md) | owl と owl-network-engine の分担、IPC の形式と保護 | DEC-025, NFR-SEC-011, NFR-SEC-012 |
| [9.10. P2P 通信](10-p2p.md) | Raw QUIC、mDNS、Peer の認証（チャネルバインディング）、ペアリング | DEC-026, FR-SYN-003 |
| [9.11. 同期](11-sync.md) | Gossip、Anti-Entropy、Quarantine、自動統合、分岐、原本の取得 | FR-SYN-*, FR-DST-* |
| [9.12. Storage Provider](12-storage-provider.md) | 保存先のアダプタ、原本の取込と検証 | FR-STG-*, DEC-005 |
| [9.13. 派生データ](13-derived.md) | 状態キャッシュ、検索用の索引、スナップショット | DEC-029, DR-054, NFR-PRF-008 |
| [9.14. バックアップと復元](14-backup.md) | Git に依存しないバックアップ、復元と検証 | NFR-BKP-*, AC-091 |
| [9.15. 例外的な削除](15-redaction.md) | 抹消できる項目、ソルト付きのハッシュ、保存義務の評価 | DEC-022, DEC-031 |
| [9.16. Git アダプタ](16-git.md) | 暗号化済みオブジェクトの任意のバックアップ | DEC-024 |
| [9.17. データ移行](17-migration.md) | 旧形式（平文の JSON Tx）からの移行と照合 | DR-042 |

## 9.0. 全体の流れ

```
コマンド
  → 状態の読込（キャッシュ＋未反映の Tx の再生）
  → decide（純粋）
  → Tx の作成（親 = 自端末の系列の末端）→ 署名 → 暗号化
  → 保存オブジェクトの原子的な追加 → Manifest の更新（署名）   ＝ 確定
  → 派生データの更新（失敗しても確定は取り消さない）
  → owl-network-engine への通知（停止していても確定は取り消さない）

受信
  owl-network-engine → Quarantine（暗号化されたまま）
  → owl が検証（形式・組織・帳簿・署名・復号・スキーマ・Membership・Tx DAG・ドメイン）
  → 合格したものだけを正本へ昇格 → 分岐があれば統合を判断
```
