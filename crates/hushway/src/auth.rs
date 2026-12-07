//! Peer の認証の手順（設計書 9.10.2）。認証用のストリームで交わすフレームと、その順序を守らせる状態機械。
//!
//! ```text
//! client → server : Hello(自分の Peer ID)
//! server → client : Hello(自分の Peer ID)
//! 各端末          : owl に AuthChallenge（Exporter の値・役割・相手が名乗る Peer ID）を渡し、署名を受け取る
//! 双方            : Proof(署名) を送る → 届いた Proof を owl に渡して判定を受け取る
//! 双方            : Verdict(受入・拒否) を送る → 双方が受け入れたときだけ認証済み
//! ```
//!
//! 署名の作成と検証は owl が行う。hushway は中身を解釈しない。

use std::fmt;

/// 証明（署名）の長さの上限（バイト）。
pub const MAX_PROOF: usize = 1024;

/// 端末の識別子（UUID）。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PeerId(pub [u8; 16]);

/// 接続上の役割。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Role {
    /// 接続した側
    Client,
    /// 待ち受けた側
    Server,
}

/// 認証用のストリームのフレーム。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AuthFrame {
    /// 名乗り
    Hello(PeerId),
    /// owl が作った証明
    Proof(Vec<u8>),
    /// 相手の証明に対する owl の判定
    Verdict(bool),
}

/// フレームを読めない。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AuthError {
    /// 種類・長さ・値が仕様に合わない
    Malformed,
}

impl fmt::Display for AuthError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Malformed => f.write_str("malformed authentication frame"),
        }
    }
}

impl std::error::Error for AuthError {}

const TAG_HELLO: u8 = 1;
const TAG_PROOF: u8 = 2;
const TAG_VERDICT: u8 = 3;

impl AuthFrame {
    /// バイト列にする（先頭 1 バイトが種類）。
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        match self {
            Self::Hello(PeerId(id)) => [&[TAG_HELLO][..], id].concat(),
            Self::Proof(proof) => [&[TAG_PROOF][..], proof].concat(),
            Self::Verdict(accepted) => vec![TAG_VERDICT, u8::from(*accepted)],
        }
    }

    /// バイト列から読む。
    ///
    /// # Errors
    ///
    /// 種類・長さ・値が仕様に合わないとき。
    pub fn decode(bytes: &[u8]) -> Result<Self, AuthError> {
        match bytes.split_first() {
            Some((&TAG_HELLO, id)) => <[u8; 16]>::try_from(id)
                .map(|id| Self::Hello(PeerId(id)))
                .map_err(|_| AuthError::Malformed),
            Some((&TAG_PROOF, proof)) if proof.len() <= MAX_PROOF => {
                Ok(Self::Proof(proof.to_vec()))
            },
            Some((&TAG_VERDICT, [0])) => Ok(Self::Verdict(false)),
            Some((&TAG_VERDICT, [1])) => Ok(Self::Verdict(true)),
            _ => Err(AuthError::Malformed),
        }
    }
}

/// 拒否の理由の種類（記録用。中身は含めない）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RejectReason {
    /// 相手が手順を守らなかった
    ProtocolViolation,
    /// owl の応答の順序や値が手順に合わない
    LocalOutOfOrder,
    /// owl が相手の証明を拒否した
    LocalRefused,
    /// 相手が自分の証明を拒否した
    PeerRefused,
    /// owl がこの端末を証明できないので断った（この端末が組織に登録されていない等）
    LocalDeclined,
}

/// 認証の状態。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AuthStatus {
    /// 手順の途中
    Pending,
    /// 双方が受け入れた
    Authenticated,
    /// 拒否した、または拒否された
    Rejected(RejectReason),
}

/// 状態機械が求める動作。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Action {
    /// 相手にフレームを送る
    Send(AuthFrame),
    /// owl に証明を求める（相手が名乗る Peer ID を添える。Exporter の値は呼び出し側が添える）
    Challenge {
        /// 相手が名乗る Peer ID
        claimed: PeerId,
    },
    /// 届いた相手の証明を owl に渡して判定を求める
    PeerProof(Vec<u8>),
    /// 双方が受け入れた。他のストリームを開いてよい
    Authenticated,
    /// 接続を切る
    Reject(RejectReason),
}

/// 一つの接続の認証の手順。
#[derive(Debug)]
pub struct AuthHandshake {
    role: Role,
    local: PeerId,
    status: AuthStatus,
    sent_hello: bool,
    peer: Option<PeerId>,
    sent_proof: bool,
    peer_proof: bool,
    judged: Option<bool>,
    peer_verdict: Option<bool>,
}

impl AuthHandshake {
    /// 役割と自分の Peer ID を決めて作る。
    #[must_use]
    pub const fn new(role: Role, local: PeerId) -> Self {
        Self {
            role,
            local,
            status: AuthStatus::Pending,
            sent_hello: false,
            peer: None,
            sent_proof: false,
            peer_proof: false,
            judged: None,
            peer_verdict: None,
        }
    }

    /// 接続の確立後に一度だけ呼ぶ。接続した側が先に名乗る。
    pub fn start(&mut self) -> Vec<Action> {
        if !self.is_pending() {
            return Vec::new();
        }
        match self.role {
            Role::Server => Vec::new(),
            Role::Client if self.sent_hello => self.reject(RejectReason::LocalOutOfOrder),
            Role::Client => {
                self.sent_hello = true;
                vec![Action::Send(AuthFrame::Hello(self.local))]
            },
        }
    }

    /// 相手のフレームを処理する。手順に合わなければ接続を切る。
    pub fn on_frame(&mut self, frame: AuthFrame) -> Vec<Action> {
        if !self.is_pending() {
            return Vec::new();
        }
        match frame {
            AuthFrame::Hello(claimed) => self.on_hello(claimed),
            AuthFrame::Proof(proof) => {
                if self.peer.is_none() || self.peer_proof {
                    return self.reject(RejectReason::ProtocolViolation);
                }
                self.peer_proof = true;
                vec![Action::PeerProof(proof)]
            },
            AuthFrame::Verdict(accepted) => {
                if !self.sent_proof || self.peer_verdict.is_some() {
                    return self.reject(RejectReason::ProtocolViolation);
                }
                self.peer_verdict = Some(accepted);
                if !accepted {
                    return self.reject(RejectReason::PeerRefused);
                }
                self.settle(Vec::new())
            },
        }
    }

    fn on_hello(&mut self, claimed: PeerId) -> Vec<Action> {
        let out_of_turn = match self.role {
            Role::Client => !self.sent_hello,
            Role::Server => false,
        };
        if self.peer.is_some() || claimed == self.local || out_of_turn {
            return self.reject(RejectReason::ProtocolViolation);
        }
        self.peer = Some(claimed);
        let mut actions = Vec::new();
        if !self.sent_hello {
            self.sent_hello = true;
            actions.push(Action::Send(AuthFrame::Hello(self.local)));
        }
        actions.push(Action::Challenge { claimed });
        actions
    }

    /// owl が作った証明を送る。証明を求める前・二度目・上限超えは手順違反として接続を切る。
    pub fn on_local_proof(&mut self, proof: Vec<u8>) -> Vec<Action> {
        if !self.is_pending() {
            return Vec::new();
        }
        if self.peer.is_none() || self.sent_proof || proof.len() > MAX_PROOF {
            return self.reject(RejectReason::LocalOutOfOrder);
        }
        self.sent_proof = true;
        vec![Action::Send(AuthFrame::Proof(proof))]
    }

    /// owl が証明を作れないので認証を断る。接続を切る。
    pub fn on_local_decline(&mut self) -> Vec<Action> {
        if !self.is_pending() {
            return Vec::new();
        }
        if self.peer.is_none() || self.sent_proof {
            return self.reject(RejectReason::LocalOutOfOrder);
        }
        self.reject(RejectReason::LocalDeclined)
    }

    /// owl の判定を相手に伝える。拒否なら接続を切る。
    pub fn on_local_verdict(&mut self, accepted: bool) -> Vec<Action> {
        if !self.is_pending() {
            return Vec::new();
        }
        if !self.peer_proof || self.judged.is_some() {
            return self.reject(RejectReason::LocalOutOfOrder);
        }
        self.judged = Some(accepted);
        let sent = vec![Action::Send(AuthFrame::Verdict(accepted))];
        if !accepted {
            self.status = AuthStatus::Rejected(RejectReason::LocalRefused);
            return [sent, vec![Action::Reject(RejectReason::LocalRefused)]].concat();
        }
        self.settle(sent)
    }

    /// 双方が受け入れていれば認証済みにする。
    fn settle(&mut self, mut actions: Vec<Action>) -> Vec<Action> {
        if self.judged == Some(true) && self.peer_verdict == Some(true) {
            self.status = AuthStatus::Authenticated;
            actions.push(Action::Authenticated);
        }
        actions
    }

    fn reject(&mut self, reason: RejectReason) -> Vec<Action> {
        self.status = AuthStatus::Rejected(reason);
        vec![Action::Reject(reason)]
    }

    fn is_pending(&self) -> bool {
        self.status == AuthStatus::Pending
    }

    /// 現在の状態。
    #[must_use]
    pub const fn status(&self) -> AuthStatus {
        self.status
    }
}
