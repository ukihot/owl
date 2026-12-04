//! 阻止条件（設計書 9.10.2・14 章 Phase 8）：quiche の公開 API で TLS Exporter の値を取り出せることを、
//! localhost の 2 つの端点を実際に接続して確かめる。あわせて接続の設定（ALPN・TLS 1.3・接続の移行の無効化・
//! 使い捨ての証明書）を確かめる。

use std::net::{SocketAddr, UdpSocket};
use std::time::{Duration, Instant};

use hushway::exporter::{self, ExporterError};
use hushway::tls::{self, EphemeralIdentity};

type TestResult<T = ()> = Result<T, Box<dyn std::error::Error>>;

/// ハンドシェイクを終えた接続の両端。
struct Link {
    client: quiche::Connection,
    server: quiche::Connection,
}

fn fresh_scid() -> TestResult<quiche::ConnectionId<'static>> {
    let mut id = [0_u8; quiche::MAX_CONN_ID_LEN];
    boring::rand::rand_bytes(&mut id)?;
    Ok(quiche::ConnectionId::from_vec(id.to_vec()))
}

fn bind() -> TestResult<(UdpSocket, SocketAddr)> {
    let socket = UdpSocket::bind("127.0.0.1:0")?;
    socket.set_read_timeout(Some(Duration::from_millis(20)))?;
    let addr = socket.local_addr()?;
    Ok((socket, addr))
}

/// 送れるだけ送る。
fn flush(conn: &mut quiche::Connection, socket: &UdpSocket) -> TestResult {
    let mut out = [0_u8; 1350];
    loop {
        match conn.send(&mut out) {
            Ok((len, info)) => {
                let datagram = out
                    .get(..len)
                    .ok_or("quiche reported a datagram larger than the buffer")?;
                let _sent = socket.send_to(datagram, info.to)?;
            },
            Err(quiche::Error::Done) => return Ok(()),
            Err(e) => return Err(e.into()),
        }
    }
}

/// 届いていれば 1 つ受け取る。
fn receive(socket: &UdpSocket, buf: &mut [u8]) -> TestResult<Option<(usize, SocketAddr)>> {
    match socket.recv_from(buf) {
        Ok(received) => Ok(Some(received)),
        Err(e)
            if matches!(
                e.kind(),
                std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
            ) =>
        {
            Ok(None)
        },
        Err(e) => Err(e.into()),
    }
}

/// localhost の UDP で、指定した設定の端点どうしを接続し、ハンドシェイクを終える。
fn handshake_with(
    mut client_config: quiche::Config,
    mut server_config: quiche::Config,
) -> TestResult<Link> {
    let (client_socket, client_addr) = bind()?;
    let (server_socket, server_addr) = bind()?;
    let mut client =
        quiche::connect(None, &fresh_scid()?, client_addr, server_addr, &mut client_config)?;
    let mut server: Option<quiche::Connection> = None;
    let deadline = Instant::now() + Duration::from_secs(10);
    let mut buf = vec![0_u8; 65535];
    loop {
        if client.is_established()
            && server
                .as_ref()
                .is_some_and(quiche::Connection::is_established)
        {
            break;
        }
        if client.is_closed() {
            return Err(format!("the client closed: {:?}", client.peer_error()).into());
        }
        if Instant::now() > deadline {
            return Err("the handshake timed out".into());
        }
        flush(&mut client, &client_socket)?;
        while let Some((len, from)) = receive(&server_socket, &mut buf)? {
            let conn = match server.as_mut() {
                Some(conn) => conn,
                None => server.insert(quiche::accept(
                    &fresh_scid()?,
                    None,
                    server_addr,
                    from,
                    &mut server_config,
                )?),
            };
            let datagram = buf
                .get_mut(..len)
                .ok_or("received more than the buffer")?;
            let _read = conn.recv(datagram, quiche::RecvInfo { from, to: server_addr })?;
        }
        if let Some(conn) = server.as_mut() {
            flush(conn, &server_socket)?;
        }
        while let Some((len, from)) = receive(&client_socket, &mut buf)? {
            let datagram = buf
                .get_mut(..len)
                .ok_or("received more than the buffer")?;
            match client.recv(datagram, quiche::RecvInfo { from, to: client_addr }) {
                Ok(_) | Err(quiche::Error::Done) => {},
                Err(e) => return Err(e.into()),
            }
        }
    }
    let server = server.ok_or("the server never received the client")?;
    Ok(Link { client, server })
}

fn handshake(identity: &EphemeralIdentity) -> TestResult<Link> {
    handshake_with(tls::client_config()?, tls::server_config(identity)?)
}

#[test]
fn exporter_matches_on_both_ends_of_a_connection() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut link = handshake(&identity)?;
    let client = exporter::peer_auth_exporter(&mut link.client)?;
    let server = exporter::peer_auth_exporter(&mut link.server)?;
    assert_eq!(client.as_bytes(), server.as_bytes(), "both ends derive the same value");
    assert_ne!(client.as_bytes(), &[0_u8; exporter::LENGTH], "the value is not left zeroed");
    Ok(())
}

#[test]
fn fr_syn_003_exporter_differs_between_connections() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut first = handshake(&identity)?;
    let mut second = handshake(&identity)?;
    let a = exporter::peer_auth_exporter(&mut first.client)?;
    let b = exporter::peer_auth_exporter(&mut second.client)?;
    assert_ne!(a.as_bytes(), b.as_bytes(), "a proof for one connection cannot serve another");
    Ok(())
}

#[test]
fn exporter_is_refused_before_the_handshake_completes() -> TestResult {
    let (_socket, local) = bind()?;
    let (_other, peer) = bind()?;
    let mut config = tls::client_config()?;
    let mut conn = quiche::connect(None, &fresh_scid()?, local, peer, &mut config)?;
    assert!(matches!(
        exporter::peer_auth_exporter(&mut conn),
        Err(ExporterError::HandshakeIncomplete)
    ));
    Ok(())
}

#[test]
fn cr2_exporter_debug_output_hides_the_value() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut link = handshake(&identity)?;
    let value = exporter::peer_auth_exporter(&mut link.client)?;
    assert_eq!(format!("{value:?}"), "Exporter(..)");
    Ok(())
}

#[test]
fn connection_uses_owl_alpn_over_tls13() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut link = handshake(&identity)?;
    assert_eq!(link.client.application_proto(), hushway::ALPN);
    assert_eq!(link.server.application_proto(), hushway::ALPN);
    let ssl: &mut boring::ssl::SslRef = link.client.as_mut();
    assert_eq!(ssl.version_str(), "TLSv1.3");
    Ok(())
}

#[test]
fn connection_refuses_a_peer_without_owl_alpn() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut client_config = tls::client_config()?;
    client_config.set_application_protos(&[b"h3"])?;
    assert!(handshake_with(client_config, tls::server_config(&identity)?).is_err());
    Ok(())
}

#[test]
fn both_ends_disable_active_migration() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let link = handshake(&identity)?;
    let from_client = link
        .server
        .peer_transport_params()
        .ok_or("no client parameters")?;
    let from_server = link
        .client
        .peer_transport_params()
        .ok_or("no server parameters")?;
    assert!(from_client.disable_active_migration);
    assert!(from_server.disable_active_migration);
    Ok(())
}

#[test]
fn server_presents_its_ephemeral_certificate() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let link = handshake(&identity)?;
    assert_eq!(link.client.peer_cert(), Some(identity.certificate_der()));
    Ok(())
}

#[test]
fn each_identity_has_a_fresh_key_and_certificate() -> TestResult {
    let a = EphemeralIdentity::generate()?;
    let b = EphemeralIdentity::generate()?;
    assert!(a.certificate_der().len() > 100, "a whole X.509 certificate in DER");
    assert_ne!(a.certificate_der(), b.certificate_der());
    Ok(())
}

#[test]
fn exporter_follows_the_specified_label_context_and_length() -> TestResult {
    let identity = EphemeralIdentity::generate()?;
    let mut link = handshake(&identity)?;
    // 設計書 9.10.2 の値を、boring の公開 API で直接導出して比べる（両端が同じ誤りをしても見逃さない）
    let mut expected = [0_u8; 32];
    let ssl: &mut boring::ssl::SslRef = link.server.as_mut();
    ssl.export_keying_material(&mut expected, "EXPORTER-owl-peer-auth", Some(&[]))?;
    let value = exporter::peer_auth_exporter(&mut link.client)?;
    assert_eq!(value.as_bytes(), &expected);
    Ok(())
}
