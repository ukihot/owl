{- | 偽の通信（設計書 11.7.1）。hushway との IPC（Phase 7）の前に、右下の通信の表示を確かめるためだけに使う。

@owl --network-demo@ のときだけ流し、状態の行に @[demo]@ と示して本物の通信と区別する。
-}
module Owl.Infrastructure.NetworkDemo
    ( runNetworkDemo
    )
where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.UUID.Types (fromWords)

import Owl.Query.NetworkPulse


-- | 待受を知らせたあと、接続・認証・拒否・ネットワークの断絶と回復を繰り返し流す。
runNetworkDemo :: (Telemetry -> IO ()) -> IO ()
runNetworkDemo emit = do
    step (300, Listening "0.0.0.0:4433")
    forever (mapM_ step script)
    where
        step (ms, tel) = threadDelay (ms * 1000) >> emit tel
        peerA = fromWords 0xa1b2c3d4 0x1111 0x2222 0x3333
        peerB = fromWords 0x0b0e5f17 0x4444 0x5555 0x6666
        reset = ReceiveFailed ConnectionReset
        script =
            [ (900, Incoming (ConnNo 0) "192.168.1.12:51820")
            , (250, Established (ConnNo 0) Listener)
            , (450, Authenticated (ConnNo 0) peerA)
            , (700, Announced 1 1)
            , (900, GossipHeard (ConnNo 0) peerA 12)
            , (1200, Dialing (ConnNo 1) "192.168.1.20:4433")
            , (250, Established (ConnNo 1) Dialer)
            , (600, AuthRejected (ConnNo 1) PeerRefused)
            , (200, Closed (ConnNo 1))
            , (1400, reset)
            , (250, reset)
            , (250, reset)
            , (1500, SendFailed NetworkUnreachable)
            , (4500, Incoming (ConnNo 2) "192.168.1.31:60211")
            , (250, Established (ConnNo 2) Listener)
            , (450, Authenticated (ConnNo 2) peerB)
            , (800, GossipHeard (ConnNo 2) peerB 3)
            , (600, Announced 2 2)
            , (1500, StreamBlocked (ConnNo 2) 6)
            , (2500, Closed (ConnNo 0))
            , (2500, Closed (ConnNo 2))
            ]
