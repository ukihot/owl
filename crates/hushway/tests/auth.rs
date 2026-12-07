//! Peer の認証の手順（設計書 9.10.2）：認証用のストリームでの名乗り・証明・判定のやり取り。
//!
//! 署名と検証は owl（Haskell）が行う。hushway は順序を守らせ、双方が受け入れたときだけ認証済みにする。

#![allow(
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    reason = "テストの補助関数は失敗を即座に知らせる（本体では禁止）"
)]

use std::collections::VecDeque;

use hushway::auth::{
    Action, AuthError, AuthFrame, AuthHandshake, AuthStatus, MAX_PROOF, PeerId, RejectReason, Role,
};
use proptest::prelude::*;

const CLIENT: PeerId = PeerId([1; 16]);
const SERVER: PeerId = PeerId([2; 16]);

/// 片側の端末：状態機械と、owl の役（証明を作り、相手の証明を判定する）。
struct Side {
    machine: AuthHandshake,
    challenged_by: Option<PeerId>,
    /// owl がまだ答えていない仕事
    pending_proof: bool,
    pending_verdict: Option<Vec<u8>>,
    /// owl が相手の証明を受け入れるか
    accepts: bool,
    authenticated: usize,
    rejected: Option<RejectReason>,
}

impl Side {
    const fn new(role: Role, me: PeerId, accepts: bool) -> Self {
        Self {
            machine: AuthHandshake::new(role, me),
            challenged_by: None,
            pending_proof: false,
            pending_verdict: None,
            accepts,
            authenticated: 0,
            rejected: None,
        }
    }

    /// 動作を処理し、相手に送るフレームを返す。
    fn absorb(&mut self, actions: Vec<Action>) -> Vec<AuthFrame> {
        let mut out = Vec::new();
        for action in actions {
            match action {
                Action::Send(frame) => out.push(frame),
                Action::Challenge { claimed } => {
                    self.challenged_by = Some(claimed);
                    self.pending_proof = true;
                },
                Action::PeerProof(proof) => self.pending_verdict = Some(proof),
                Action::Authenticated => self.authenticated += 1,
                Action::Reject(reason) => self.rejected = Some(reason),
            }
        }
        out
    }
}

/// 送られたフレームと owl の返事を、`choices` が決める順で一つずつ処理する。
fn run(client: &mut Side, server: &mut Side, choices: &[u8]) {
    let mut to_server: VecDeque<AuthFrame> = VecDeque::new();
    let mut to_client: VecDeque<AuthFrame> = VecDeque::new();
    let start = client.machine.start();
    to_server.extend(client.absorb(start));
    let start = server.machine.start();
    to_client.extend(server.absorb(start));
    let mut choice = choices.iter().copied().cycle();
    for _ in 0..64 {
        let mut ready: Vec<u8> = Vec::new();
        if !to_server.is_empty() {
            ready.push(0);
        }
        if !to_client.is_empty() {
            ready.push(1);
        }
        for (tag, side) in [(2, &*client), (4, &*server)] {
            if side.pending_proof {
                ready.push(tag);
            }
            if side.pending_verdict.is_some() {
                ready.push(tag + 1);
            }
        }
        if ready.is_empty() {
            return;
        }
        let pick = usize::from(choice.next().unwrap_or(0)) % ready.len();
        match ready[pick] {
            0 => {
                let frame = to_server.pop_front().expect("ready");
                let actions = server.machine.on_frame(frame);
                to_client.extend(server.absorb(actions));
            },
            1 => {
                let frame = to_client.pop_front().expect("ready");
                let actions = client.machine.on_frame(frame);
                to_server.extend(client.absorb(actions));
            },
            tag => {
                let (side, outbox) = if tag < 4 {
                    (&mut *client, &mut to_server)
                } else {
                    (&mut *server, &mut to_client)
                };
                let actions = if tag % 2 == 0 {
                    side.pending_proof = false;
                    let proof = side.challenged_by.expect("challenged").0.to_vec();
                    side.machine.on_local_proof(proof)
                } else {
                    side.pending_verdict = None;
                    side.machine.on_local_verdict(side.accepts)
                };
                outbox.extend(side.absorb(actions));
            },
        }
    }
    panic!("the exchange did not settle");
}

proptest! {
    #[test]
    fn fr_syn_003_both_ends_authenticate_whatever_the_order(
        choices in prop::collection::vec(any::<u8>(), 1..32),
    ) {
        let mut client = Side::new(Role::Client, CLIENT, true);
        let mut server = Side::new(Role::Server, SERVER, true);
        run(&mut client, &mut server, &choices);
        prop_assert_eq!(client.machine.status(), AuthStatus::Authenticated);
        prop_assert_eq!(server.machine.status(), AuthStatus::Authenticated);
        prop_assert_eq!((client.authenticated, server.authenticated), (1, 1));
        prop_assert_eq!(client.challenged_by, Some(SERVER));
        prop_assert_eq!(server.challenged_by, Some(CLIENT));
    }

    #[test]
    fn fr_mem_001_one_refusal_rejects_both_ends(
        choices in prop::collection::vec(any::<u8>(), 1..32),
        client_accepts in any::<bool>(),
    ) {
        let mut client = Side::new(Role::Client, CLIENT, client_accepts);
        let mut server = Side::new(Role::Server, SERVER, !client_accepts);
        run(&mut client, &mut server, &choices);
        prop_assert_eq!((client.authenticated, server.authenticated), (0, 0));
        let (refuser, refused) = if client_accepts { (&server, &client) } else { (&client, &server) };
        prop_assert_eq!(refuser.machine.status(), AuthStatus::Rejected(RejectReason::LocalRefused));
        prop_assert_eq!(refused.machine.status(), AuthStatus::Rejected(RejectReason::PeerRefused));
    }

    #[test]
    fn frames_round_trip(frame in any_frame()) {
        prop_assert_eq!(AuthFrame::decode(&frame.encode())?, frame);
    }
}

fn any_frame() -> impl Strategy<Value = AuthFrame> {
    prop_oneof![
        any::<[u8; 16]>().prop_map(|id| AuthFrame::Hello(PeerId(id))),
        prop::collection::vec(any::<u8>(), 0..=MAX_PROOF).prop_map(AuthFrame::Proof),
        any::<bool>().prop_map(AuthFrame::Verdict),
    ]
}

/// 名乗りを交わし、owl に証明を求められた状態の待受側。
fn server_challenged() -> AuthHandshake {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    assert_eq!(server.start(), []);
    let actions = server.on_frame(AuthFrame::Hello(CLIENT));
    assert_eq!(
        actions,
        [Action::Send(AuthFrame::Hello(SERVER)), Action::Challenge { claimed: CLIENT }]
    );
    server
}

fn violated(machine: &AuthHandshake) -> bool {
    machine.status() == AuthStatus::Rejected(RejectReason::ProtocolViolation)
}

#[test]
fn the_client_names_itself_first() {
    let mut client = AuthHandshake::new(Role::Client, CLIENT);
    assert_eq!(client.start(), [Action::Send(AuthFrame::Hello(CLIENT))]);
    assert_eq!(client.status(), AuthStatus::Pending);
}

#[test]
fn a_proof_before_the_peer_names_itself_is_a_violation() {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    let actions = server.on_frame(AuthFrame::Proof(vec![1]));
    assert_eq!(actions, [Action::Reject(RejectReason::ProtocolViolation)]);
    assert!(violated(&server));
}

#[test]
fn a_second_hello_is_a_violation() {
    let mut server = server_challenged();
    let _ignored = server.on_frame(AuthFrame::Hello(CLIENT));
    assert!(violated(&server));
}

#[test]
fn a_peer_cannot_claim_our_own_identity() {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    let _ignored = server.on_frame(AuthFrame::Hello(SERVER));
    assert!(violated(&server));
}

#[test]
fn a_verdict_before_our_proof_was_sent_is_a_violation() {
    let mut server = server_challenged();
    let _ignored = server.on_frame(AuthFrame::Verdict(true));
    assert!(violated(&server));
}

#[test]
fn a_second_proof_is_a_violation() {
    let mut server = server_challenged();
    assert_eq!(server.on_frame(AuthFrame::Proof(vec![9])), [Action::PeerProof(vec![9])]);
    let _ignored = server.on_frame(AuthFrame::Proof(vec![9]));
    assert!(violated(&server));
}

#[test]
fn a_server_that_speaks_before_the_client_is_a_violation() {
    let mut client = AuthHandshake::new(Role::Client, CLIENT);
    let _ignored = client.on_frame(AuthFrame::Hello(SERVER));
    assert!(violated(&client), "the client has not named itself yet");
}

#[test]
fn owl_answering_out_of_order_rejects_the_connection() {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    assert_eq!(server.on_local_proof(vec![1]), [Action::Reject(RejectReason::LocalOutOfOrder)]);
    let mut server = server_challenged();
    assert_eq!(
        server.on_local_verdict(true),
        [Action::Reject(RejectReason::LocalOutOfOrder)],
        "no peer proof has been judged"
    );
    let mut server = server_challenged();
    let _ignored = server.on_local_proof(vec![1]);
    assert_eq!(server.on_local_proof(vec![1]), [Action::Reject(RejectReason::LocalOutOfOrder)]);
}

#[test]
fn an_oversized_local_proof_is_not_sent() {
    let mut server = server_challenged();
    assert_eq!(
        server.on_local_proof(vec![0; MAX_PROOF + 1]),
        [Action::Reject(RejectReason::LocalOutOfOrder)]
    );
}

#[test]
fn authentication_waits_for_both_verdicts() {
    let mut server = server_challenged();
    assert_eq!(server.on_local_proof(vec![5]), [Action::Send(AuthFrame::Proof(vec![5]))]);
    assert_eq!(server.on_frame(AuthFrame::Verdict(true)), []);
    assert_eq!(
        server.status(),
        AuthStatus::Pending,
        "the peer accepted, we have not judged yet"
    );
    let _ignored = server.on_frame(AuthFrame::Proof(vec![6]));
    assert_eq!(
        server.on_local_verdict(true),
        [Action::Send(AuthFrame::Verdict(true)), Action::Authenticated]
    );
    assert_eq!(server.status(), AuthStatus::Authenticated);
}

#[test]
fn nothing_happens_after_a_rejection() {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    let _ignored = server.on_frame(AuthFrame::Verdict(true));
    assert!(violated(&server));
    assert_eq!(server.on_frame(AuthFrame::Hello(CLIENT)), []);
    assert_eq!(server.on_local_proof(vec![1]), []);
    assert_eq!(server.on_local_verdict(true), []);
    assert!(violated(&server));
}

#[test]
fn nfr_sec_014_malformed_frames_are_refused() {
    let oversized = [&[2_u8][..], &vec![0; MAX_PROOF + 1]].concat();
    let long_hello = [&[1_u8][..], &[0; 17]].concat();
    for (bytes, expected) in [
        (&[][..], AuthError::Malformed),
        (&[9, 0][..], AuthError::Malformed),
        (&[1, 0, 0][..], AuthError::Malformed),
        (&[3][..], AuthError::Malformed),
        (&[3, 2][..], AuthError::Malformed),
        (&[3, 1, 1][..], AuthError::Malformed),
        (&[3, 0, 0][..], AuthError::Malformed),
        (&long_hello[..], AuthError::Malformed),
        (&oversized[..], AuthError::Malformed),
    ] {
        assert_eq!(AuthFrame::decode(bytes), Err(expected), "{bytes:?}");
    }
}

#[test]
fn fr_syn_003_owl_may_decline_a_challenge_it_cannot_prove() {
    let mut server = AuthHandshake::new(Role::Server, SERVER);
    let actions = server.on_frame(AuthFrame::Hello(CLIENT));
    assert!(actions.contains(&Action::Challenge { claimed: CLIENT }));
    let declined = server.on_local_decline();
    assert_eq!(declined, vec![Action::Reject(RejectReason::LocalDeclined)]);
    assert_eq!(server.status(), AuthStatus::Rejected(RejectReason::LocalDeclined));
    assert_eq!(server.on_local_proof(vec![1]), Vec::new(), "nothing after declining");
}

#[test]
fn a_decline_before_the_challenge_or_after_proving_is_out_of_order() {
    let mut early = AuthHandshake::new(Role::Server, SERVER);
    assert_eq!(early.on_local_decline(), vec![Action::Reject(RejectReason::LocalOutOfOrder)]);
    let mut late = AuthHandshake::new(Role::Server, SERVER);
    let _challenged = late.on_frame(AuthFrame::Hello(CLIENT));
    let _proved = late.on_local_proof(vec![1]);
    assert_eq!(late.on_local_decline(), vec![Action::Reject(RejectReason::LocalOutOfOrder)]);
}
