{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}


{-# OPTIONS_GHC -Wno-orphans #-}
module Ouroboros.Network.Tracing.PeerSelection () where

import Data.Aeson (Value (String), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.List qualified as List
import Data.Text (Text, pack)
import Numeric (showOct)

import Cardano.Logging
import Ouroboros.Network.Diffusion.EgressStanding (StandingChange (..),
           StandingClass (..), StandingCounts, TraceEgressStanding (..),
           countOf, standingClassName)
import Ouroboros.Network.Diffusion.PoolRelays (TracePoolRelays (..))
import Ouroboros.Network.Diffusion.Types qualified as Diff
import Ouroboros.Network.OrphanInstances ()
import Ouroboros.Network.PeerSelection.LedgerPeers (NumberOfPeers (..),
           PoolStake (..), TraceLedgerPeers (..))

import Ouroboros.Network.Tracing.PeerSelection.Governor ()
import Ouroboros.Network.Tracing.PeerSelection.PeerStateActions ()
import Ouroboros.Network.Tracing.PeerSelection.RootPeersDNS.DNSActions ()
import Ouroboros.Network.Tracing.PeerSelection.RootPeersDNS.LocalRootPeers ()
import Ouroboros.Network.Tracing.PeerSelection.RootPeersDNS.PublicRootPeers ()
import Ouroboros.Network.Tracing.TxSubmission ()

--------------------------------------------------------------------------------
-- DiffusionInit Tracer.
--------------------------------------------------------------------------------

instance (Show ntnAddr, Show ntcAddr) =>
  LogFormatting (Diff.DiffusionTracer ntnAddr ntcAddr) where
  forMachine _dtal (Diff.RunServer sockAddr) = mconcat
    [ "kind" .= String "RunServer"
    , "socketAddress" .= String (pack (show sockAddr))
    ]

  forMachine _dtal (Diff.RunLocalServer localAddress) = mconcat
    [ "kind" .= String "RunLocalServer"
    , "localAddress" .= String (pack (show localAddress))
    ]
  forMachine _dtal (Diff.UsingSystemdSocket localAddress) = mconcat
    [ "kind" .= String "UsingSystemdSocket"
    , "path" .= String (pack . show $ localAddress)
    ]

  forMachine _dtal (Diff.CreateSystemdSocketForSnocketPath localAddress) = mconcat
    [ "kind" .= String "CreateSystemdSocketForSnocketPath"
    , "path" .= String (pack . show $ localAddress)
    ]
  forMachine _dtal (Diff.CreatedLocalSocket localAddress) = mconcat
    [ "kind" .= String "CreatedLocalSocket"
    , "path" .= String (pack . show $ localAddress)
    ]
  forMachine _dtal (Diff.ConfiguringLocalSocket localAddress socket) = mconcat
    [ "kind" .= String "ConfiguringLocalSocket"
    , "path" .= String (pack . show $ localAddress)
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.ConfiguredLocalSocket localAddress socket) = mconcat
    [ "kind" .= String "ConfiguredLocalSocket"
    , "path" .= String (pack . show $ localAddress)
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.ListeningLocalSocket localAddress socket) = mconcat
    [ "kind" .= String "ListeningLocalSocket"
    , "path" .=  String (pack . show $ localAddress)
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.LocalSocketUp localAddress fd) = mconcat
    [ "kind" .= String "LocalSocketUp"
    , "path" .= String (pack . show $ localAddress)
    , "socket" .= String (pack (show fd))
    ]
  forMachine _dtal (Diff.InsecureLocalSocketDirectory localAddress mode) = mconcat
    [ "kind" .= String "InsecureLocalSocketDirectory"
    , "path" .= String (pack . show $ localAddress)
    , "mode" .= String (pack (showString "0o" . showOct mode $ ""))
    ]
  forMachine _dtal (Diff.InsecureLocalSocketPermissions localAddress mode) = mconcat
    [ "kind" .= String "InsecureLocalSocketPermissions"
    , "path" .= String (pack . show $ localAddress)
    , "mode" .= String (pack (showString "0o" . showOct mode $ ""))
    ]
  forMachine _dtal (Diff.CreatingServerSocket socket) = mconcat
    [ "kind" .= String "CreatingServerSocket"
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.ListeningServerSocket socket) = mconcat
    [ "kind" .= String "ListeningServerSocket"
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.ServerSocketUp socket) = mconcat
    [ "kind" .= String "ServerSocketUp"
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.ConfiguringServerSocket socket) = mconcat
    [ "kind" .= String "ConfiguringServerSocket"
    , "socket" .= String (pack (show socket))
    ]
  forMachine _dtal (Diff.UnsupportedLocalSystemdSocket path) = mconcat
    [ "kind" .= String "UnsupportedLocalSystemdSocket"
    , "path" .= String (pack (show path))
    ]
  forMachine _dtal Diff.UnsupportedReadySocketCase = mconcat
    [ "kind" .= String "UnsupportedReadySocketCase"
    ]
  forMachine _dtal (Diff.DiffusionErrored exception) = mconcat
    [ "kind" .= String "DiffusionErrored"
    , "error" .= String (pack (show exception))
    ]
  forMachine _dtal (Diff.SystemdSocketConfiguration config) = mconcat
    [ "kind" .= String "SystemdSocketConfiguration"
    , "path" .= String (pack (show config))
    ]

instance MetaTrace (Diff.DiffusionTracer ntnAddr ntcAddr) where
    namespaceFor Diff.RunServer {} =
      Namespace [] ["RunServer"]
    namespaceFor Diff.RunLocalServer {} =
      Namespace [] ["RunLocalServer"]
    namespaceFor Diff.UsingSystemdSocket {} =
      Namespace [] ["UsingSystemdSocket"]
    namespaceFor Diff.CreateSystemdSocketForSnocketPath {} =
      Namespace [] ["CreateSystemdSocketForSnocketPath"]
    namespaceFor Diff.CreatedLocalSocket {} =
      Namespace [] ["CreatedLocalSocket"]
    namespaceFor Diff.ConfiguringLocalSocket {} =
      Namespace [] ["ConfiguringLocalSocket"]
    namespaceFor Diff.ConfiguredLocalSocket {} =
      Namespace [] ["ConfiguredLocalSocket"]
    namespaceFor Diff.ListeningLocalSocket {} =
      Namespace [] ["ListeningLocalSocket"]
    namespaceFor Diff.LocalSocketUp {} =
      Namespace [] ["LocalSocketUp"]
    namespaceFor Diff.InsecureLocalSocketDirectory {} =
      Namespace [] ["InsecureLocalSocket", "Directory"]
    namespaceFor Diff.InsecureLocalSocketPermissions {} =
      Namespace [] ["InsecureLocalSocket", "Permissions"]
    namespaceFor Diff.CreatingServerSocket {} =
      Namespace [] ["CreatingServerSocket"]
    namespaceFor Diff.ListeningServerSocket {} =
      Namespace [] ["ListeningServerSocket"]
    namespaceFor Diff.ServerSocketUp {} =
      Namespace [] ["ServerSocketUp"]
    namespaceFor Diff.ConfiguringServerSocket {} =
      Namespace [] ["ConfiguringServerSocket"]
    namespaceFor Diff.UnsupportedLocalSystemdSocket {} =
      Namespace [] ["UnsupportedLocalSystemdSocket"]
    namespaceFor Diff.UnsupportedReadySocketCase {} =
      Namespace [] ["UnsupportedReadySocketCase"]
    namespaceFor Diff.DiffusionErrored {} =
      Namespace [] ["DiffusionErrored"]
    namespaceFor Diff.SystemdSocketConfiguration {} =
      Namespace [] ["SystemdSocketConfiguration"]

    severityFor (Namespace _ ["RunServer"]) _ = Just Info
    severityFor (Namespace _ ["RunLocalServer"]) _ = Just Info
    severityFor (Namespace _ ["UsingSystemdSocket"]) _ = Just Info
    severityFor (Namespace _ ["CreateSystemdSocketForSnocketPath"]) _ = Just Info
    severityFor (Namespace _ ["CreatedLocalSocket"]) _ = Just Info
    severityFor (Namespace _ ["ConfiguringLocalSocket"]) _ = Just Info
    severityFor (Namespace _ ["ConfiguredLocalSocket"]) _ = Just Info
    severityFor (Namespace _ ["ListeningLocalSocket"]) _ = Just Info
    severityFor (Namespace _ ["LocalSocketUp"]) _ = Just Info
    severityFor (Namespace _ ["InsecureLocalSocket", "Directory"]) _ = Just Warning
    severityFor (Namespace _ ["InsecureLocalSocket", "Permissions"]) _ = Just Warning
    severityFor (Namespace _ ["CreatingServerSocket"]) _ = Just Info
    severityFor (Namespace _ ["ListeningServerSocket"]) _ = Just Info
    severityFor (Namespace _ ["ServerSocketUp"]) _ = Just Info
    severityFor (Namespace _ ["ConfiguringServerSocket"]) _ = Just Info
    severityFor (Namespace _ ["UnsupportedLocalSystemdSocket"]) _ = Just Warning
    severityFor (Namespace _ ["UnsupportedReadySocketCase"]) _ = Just Info
    severityFor (Namespace _ ["DiffusionErrored"]) _ = Just Critical
    severityFor (Namespace _ ["SystemdSocketConfiguration"]) _ = Just Warning
    severityFor _ _ = Nothing

    documentFor (Namespace _ ["RunServer"]) = Just
      "RunServer"
    documentFor (Namespace _ ["RunLocalServer"]) = Just
      "RunLocalServer"
    documentFor (Namespace _ ["UsingSystemdSocket"]) = Just
      "UsingSystemdSocket"
    documentFor (Namespace _ ["CreateSystemdSocketForSnocketPath"]) = Just
      "CreateSystemdSocketForSnocketPath"
    documentFor (Namespace _ ["CreatedLocalSocket"]) = Just
      "CreatedLocalSocket"
    documentFor (Namespace _ ["ConfiguringLocalSocket"]) = Just
      "ConfiguringLocalSocket"
    documentFor (Namespace _ ["ConfiguredLocalSocket"]) = Just $ mconcat
      [ "ConfiguredLocalSocket: the local socket's permissions have been "
      , "restricted (POSIX: mode 0600)."
      ]
    documentFor (Namespace _ ["ListeningLocalSocket"]) = Just
      "ListeningLocalSocket"
    documentFor (Namespace _ ["LocalSocketUp"]) = Just
      "LocalSocketUp"
    documentFor (Namespace _ ["InsecureLocalSocket", "Directory"]) = Just $ mconcat
      [ "InsecureLocalSocketDirectory: the parent directory of the local "
      , "socket has group or other write permission, leaving the socket "
      , "vulnerable to manipulation by another local user with write access "
      , "to that directory."
      ]
    documentFor (Namespace _ ["InsecureLocalSocket", "Permissions"]) = Just $ mconcat
      [ "InsecureLocalSocketPermissions: the local socket has other-read or "
      , "other-write permissions."
      ]
    documentFor (Namespace _ ["CreatingServerSocket"]) = Just
      "CreatingServerSocket"
    documentFor (Namespace _ ["ListeningServerSocket"]) = Just
      "ListeningServerSocket"
    documentFor (Namespace _ ["ServerSocketUp"]) = Just
      "ServerSocketUp"
    documentFor (Namespace _ ["ConfiguringServerSocket"]) = Just
      "ConfiguringServerSocket"
    documentFor (Namespace _ ["UnsupportedLocalSystemdSocket"]) = Just
      "UnsupportedLocalSystemdSocket"
    documentFor (Namespace _ ["UnsupportedReadySocketCase"]) = Just
      "UnsupportedReadySocketCase"
    documentFor (Namespace _ ["DiffusionErrored"]) = Just
      "DiffusionErrored"
    documentFor (Namespace _ ["SystemdSocketConfiguration"]) = Just
      "SystemdSocketConfiguration"
    documentFor _ = Nothing

    allNamespaces = [
        Namespace [] ["RunServer"]
      , Namespace [] ["RunLocalServer"]
      , Namespace [] ["UsingSystemdSocket"]
      , Namespace [] ["CreateSystemdSocketForSnocketPath"]
      , Namespace [] ["CreatedLocalSocket"]
      , Namespace [] ["ConfiguringLocalSocket"]
      , Namespace [] ["ConfiguredLocalSocket"]
      , Namespace [] ["ListeningLocalSocket"]
      , Namespace [] ["LocalSocketUp"]
      , Namespace [] ["InsecureLocalSocket", "Directory"]
      , Namespace [] ["InsecureLocalSocket", "Permissions"]
      , Namespace [] ["CreatingServerSocket"]
      , Namespace [] ["ListeningServerSocket"]
      , Namespace [] ["ServerSocketUp"]
      , Namespace [] ["ConfiguringServerSocket"]
      , Namespace [] ["UnsupportedLocalSystemdSocket"]
      , Namespace [] ["UnsupportedReadySocketCase"]
      , Namespace [] ["DiffusionErrored"]
      , Namespace [] ["SystemdSocketConfiguration"]
      ]

--------------------------------------------------------------------------------
-- LedgerPeers Tracer.
--------------------------------------------------------------------------------

instance LogFormatting TraceLedgerPeers where
  forMachine _dtal (PickedLedgerPeer addr _ackStake stake) =
    mconcat
      [ "kind" .= String "PickedLedgerPeer"
      , "address" .= show addr
      , "relativeStake" .= (realToFrac (unPoolStake stake) :: Double)
      ]
  forMachine _dtal (PickedLedgerPeers (NumberOfPeers n) addrs) =
    mconcat
      [ "kind" .= String "PickedLedgerPeers"
      , "desiredCount" .= n
      , "count" .= List.length addrs
      , "addresses" .= show addrs
      ]
  forMachine _dtal (PickedBigLedgerPeer addr _ackStake stake) =
    mconcat
      [ "kind" .= String "PickedBigLedgerPeer"
      , "address" .= show addr
      , "relativeStake" .= (realToFrac (unPoolStake stake) :: Double)
      ]
  forMachine _dtal (PickedBigLedgerPeers (NumberOfPeers n) addrs) =
    mconcat
      [ "kind" .= String "PickedBigLedgerPeers"
      , "desiredCount" .= n
      , "count" .= List.length addrs
      , "addresses" .= show addrs
      ]
  forMachine _dtal (FetchingNewLedgerState cnt bigCnt) =
    mconcat
      [ "kind" .= String "FetchingNewLedgerState"
      , "numberOfLedgerPeers" .= cnt
      , "numberOfBigLedgerPeers" .= bigCnt
      ]
  forMachine _dtal DisabledLedgerPeers =
    mconcat
      [ "kind" .= String "DisabledLedgerPeers"
      ]
  forMachine _dtal (TraceUseLedgerPeers ulp) =
    mconcat
      [ "kind" .= String "UseLedgerPeers"
      , "useLedgerPeers" .= ulp
      ]
  forMachine _dtal WaitingOnRequest =
    mconcat
      [ "kind" .= String "WaitingOnRequest"
      ]
  forMachine _dtal (RequestForPeers (NumberOfPeers np)) =
    mconcat
      [ "kind" .= String "RequestForPeers"
      , "numberOfPeers" .= np
      ]
  forMachine _dtal (ReusingLedgerState cnt age) =
    mconcat
      [ "kind" .= String "ReusingLedgerState"
      , "numberOfPools" .= cnt
      , "ledgerStateAge" .= age
      ]
  forMachine _dtal FallingBackToPublicRootPeers =
    mconcat
      [ "kind" .= String "FallingBackToPublicRootPeers"
      ]
  forMachine _dtal (NotEnoughLedgerPeers (NumberOfPeers target) numOfLedgerPeers) =
    mconcat
      [ "kind" .= String "NotEnoughLedgerPeers"
      , "target" .= target
      , "numOfLedgerPeers" .= numOfLedgerPeers
      ]
  forMachine _dtal (NotEnoughBigLedgerPeers (NumberOfPeers target) numOfBigLedgerPeers) =
    mconcat
      [ "kind" .= String "NotEnoughBigLedgerPeers"
      , "target" .= target
      , "numOfBigLedgerPeers" .= numOfBigLedgerPeers
      ]
  forMachine _dtal (TraceLedgerPeersDomains daps) =
    mconcat
      [ "kind" .= String "TraceLedgerPeersDomains"
      , "domainAccessPoints" .= daps
      ]
  forMachine _dtal UsingBigLedgerPeerSnapshot =
    mconcat
      [ "kind" .= String "UsingBigLedgerPeerSnapshot"
      ]

instance MetaTrace TraceLedgerPeers where
    namespaceFor PickedLedgerPeer {} =
      Namespace [] ["PickedLedgerPeer"]
    namespaceFor PickedLedgerPeers {} =
      Namespace [] ["PickedLedgerPeers"]
    namespaceFor PickedBigLedgerPeer {} =
      Namespace [] ["PickedBigLedgerPeer"]
    namespaceFor PickedBigLedgerPeers {} =
      Namespace [] ["PickedBigLedgerPeers"]
    namespaceFor FetchingNewLedgerState {} =
      Namespace [] ["FetchingNewLedgerState"]
    namespaceFor DisabledLedgerPeers {} =
      Namespace [] ["DisabledLedgerPeers"]
    namespaceFor TraceUseLedgerPeers {} =
      Namespace [] ["TraceUseLedgerPeers"]
    namespaceFor WaitingOnRequest {} =
      Namespace [] ["WaitingOnRequest"]
    namespaceFor RequestForPeers {} =
      Namespace [] ["RequestForPeers"]
    namespaceFor ReusingLedgerState {} =
      Namespace [] ["ReusingLedgerState"]
    namespaceFor FallingBackToPublicRootPeers {} =
      Namespace [] ["FallingBackToPublicRootPeers"]
    namespaceFor NotEnoughLedgerPeers {} =
      Namespace [] ["NotEnoughLedgerPeers"]
    namespaceFor NotEnoughBigLedgerPeers {} =
      Namespace [] ["NotEnoughBigLedgerPeers"]
    namespaceFor TraceLedgerPeersDomains {} =
      Namespace [] ["TraceLedgerPeersDomains"]
    namespaceFor UsingBigLedgerPeerSnapshot {} =
      Namespace [] ["UsingBigLedgerPeerSnapshot"]

    severityFor (Namespace _ ["PickedLedgerPeer"]) _             = Just Debug
    severityFor (Namespace _ ["PickedLedgerPeers"]) _            = Just Info
    severityFor (Namespace _ ["PickedBigLedgerPeer"]) _          = Just Debug
    severityFor (Namespace _ ["PickedBigLedgerPeers"]) _         = Just Info
    severityFor (Namespace _ ["FetchingNewLedgerState"]) _       = Just Info
    severityFor (Namespace _ ["DisabledLedgerPeers"]) _          = Just Info
    severityFor (Namespace _ ["TraceUseLedgerAfter"]) _          = Just Info
    severityFor (Namespace _ ["WaitingOnRequest"]) _             = Just Debug
    severityFor (Namespace _ ["RequestForPeers"]) _              = Just Debug
    severityFor (Namespace _ ["ReusingLedgerState"]) _           = Just Debug
    severityFor (Namespace _ ["FallingBackToPublicRootPeers"]) _ = Just Info
    severityFor (Namespace _ ["NotEnoughLedgerPeers"]) _         = Just Warning
    severityFor (Namespace _ ["NotEnoughBigLedgerPeers"]) _      = Just Warning
    severityFor (Namespace _ ["TraceLedgerPeersDomains"]) _      = Just Debug
    severityFor (Namespace _ ["UsingBigLedgerPeerSnapshot"]) _   = Just Debug
    severityFor _ _                                              = Nothing

    documentFor (Namespace _ ["PickedLedgerPeer"]) = Just
      "Trace for a peer picked with accumulated and relative stake of its pool."
    documentFor (Namespace _ ["PickedLedgerPeers"]) = Just
      "Trace for the number of peers we wanted to pick and the list of peers picked."
    documentFor (Namespace _ ["PickedBigLedgerPeer"]) = Just
      "Trace for a big ledger peer picked with accumulated and relative stake of its pool."
    documentFor (Namespace _ ["PickedBigLedgerPeers"]) = Just
      "Trace for the number of big ledger peers we wanted to pick and the list of peers picked."
    documentFor (Namespace _ ["FetchingNewLedgerState"]) = Just $ mconcat
      [ "Trace for fetching a new list of peers from the ledger. Int is the number of peers"
      , " returned."
      ]
    documentFor (Namespace _ ["DisabledLedgerPeers"]) = Just
      "Trace for when getting peers from the ledger is disabled, that is DontUseLedger."
    documentFor (Namespace _ ["TraceUseLedgerAfter"]) = Just
      "Trace UseLedgerAfter value."
    documentFor (Namespace _ ["WaitingOnRequest"]) = Just
      ""
    documentFor (Namespace _ ["RequestForPeers"]) = Just
      "RequestForPeers (NumberOfPeers 1)"
    documentFor (Namespace _ ["ReusingLedgerState"]) = Just
      ""
    documentFor (Namespace _ ["FallingBackToPublicRootPeers"]) = Just
      ""
    documentFor (Namespace _ ["TraceLedgerPeersDomains"]) = Just
      ""
    documentFor (Namespace _ ["UsingBigLedgerPeerSnapshot"]) = Just $ mconcat
      [ "Trace for when a request for big ledger peers is fulfilled from the snapshot file"
      , " specified in the topology file."]
    documentFor _ = Nothing

    allNamespaces = [
        Namespace [] ["PickedLedgerPeer"]
      , Namespace [] ["PickedLedgerPeers"]
      , Namespace [] ["PickedBigLedgerPeer"]
      , Namespace [] ["PickedBigLedgerPeers"]
      , Namespace [] ["FetchingNewLedgerState"]
      , Namespace [] ["DisabledLedgerPeers"]
      , Namespace [] ["TraceUseLedgerAfter"]
      , Namespace [] ["WaitingOnRequest"]
      , Namespace [] ["RequestForPeers"]
      , Namespace [] ["ReusingLedgerState"]
      , Namespace [] ["FallingBackToPublicRootPeers"]
      , Namespace [] ["NotEnoughLedgerPeers"]
      , Namespace [] ["NotEnoughBigLedgerPeers"]
      , Namespace [] ["TraceLedgerPeersDomains"]
      , Namespace [] ["UsingBigLedgerPeerSnapshot"]
      ]

--
-- Pool relays: the big-ledger pools' relays behind the egress scheduler's
-- credit buckets
--

instance LogFormatting TracePoolRelays where
  forMachine _dtal (PoolRelaysPolled pools kept addresses held cut unplaced) =
    mconcat
      [ "kind" .= String "PoolRelaysPolled"
      , "pools" .= pools
      , "kept" .= kept
      , "addresses" .= addresses
      , "held" .= held
      , "cut" .= cut
      , "unplaced" .= unplaced
      ]
  forMachine _dtal PoolRelaysDisabled =
    mconcat
      [ "kind" .= String "PoolRelaysDisabled"
      ]
  forMachine _dtal (PoolRelaysResolveFailed reason) =
    mconcat
      [ "kind" .= String "PoolRelaysResolveFailed"
      , "reason" .= reason
      ]

  forHuman = pack . show

instance MetaTrace TracePoolRelays where
    namespaceFor PoolRelaysPolled {}        = Namespace [] ["Polled"]
    namespaceFor PoolRelaysDisabled {}      = Namespace [] ["Disabled"]
    namespaceFor PoolRelaysResolveFailed {} = Namespace [] ["ResolveFailed"]

    severityFor (Namespace _ ["Polled"]) _        = Just Info
    severityFor (Namespace _ ["Disabled"]) _      = Just Info
    severityFor (Namespace _ ["ResolveFailed"]) _ = Just Warning
    severityFor _ _                               = Nothing

    documentFor (Namespace _ ["Polled"]) = Just $ mconcat
      [ "A poll of the ledger's big pools is through: the pools in the list, how many"
      , " kept their credit bucket from the poll before, the relay addresses indexed,"
      , " the names kept as last known because their lookup failed for the moment,"
      , " the relays, targets and addresses the bounds left out, and the addresses"
      , " beyond the budget." ]
    documentFor (Namespace _ ["Disabled"]) = Just
      "Ledger peers are disabled, so no pool has a credit bucket."
    documentFor (Namespace _ ["ResolveFailed"]) = Just
      "Resolving the relays failed; the previous index stays until the next poll."
    documentFor _ = Nothing

    allNamespaces = [
        Namespace [] ["Polled"]
      , Namespace [] ["Disabled"]
      , Namespace [] ["ResolveFailed"]
      ]

--
-- Egress standing: the standings the connections hold in scheduled egress
--

instance Show addr => LogFormatting (TraceEgressStanding addr) where
  forMachine _dtal (EgressStandingCounts connections entered pool) =
    mconcat
      [ "kind" .= String "EgressStandingCounts"
      , "connections" .= countsObject connections
      , "entered" .= countsObject entered
      , "pool" .= countsObject pool
      ]
    where
      countsObject :: StandingCounts -> Value
      countsObject counts =
        object [ Key.fromString (standingClassName c) .= countOf c counts
               | c <- standingClasses ]
  forMachine _dtal (EgressStandingChanges changes) =
    mconcat
      [ "kind" .= String "EgressStandingChanges"
      , "changes" .= map changeObject changes
      ]
    where
      changeObject :: Show a => StandingChange a -> Value
      changeObject StandingChange { scKey, scAddr, scOld, scNew, scPool, scHeldFor, scHotUpstream } =
        object
          [ "connection" .= scKey
          , "peer" .= String (pack (show scAddr))
          , "from" .= (standingClassName <$> scOld)
          , "to" .= (standingClassName <$> scNew)
          , "pool" .= scPool
          , "heldFor" .= seconds scHeldFor
          , "hotUpstream" .= (seconds <$> scHotUpstream)
          ]

      seconds :: Real t => t -> Double
      seconds = realToFrac

  forHuman = pack . show

  asMetrics (EgressStandingCounts connections entered pool) =
    concat [ [ IntM (standingMetric c ".connections") (fromIntegral (countOf c connections))
             , IntM (standingMetric c ".entered") (fromIntegral (countOf c entered))
             , IntM (standingMetric c ".pool") (fromIntegral (countOf c pool)) ]
           | c <- standingClasses ]
  asMetrics EgressStandingChanges {} = []

standingClasses :: [StandingClass]
standingClasses = [minBound .. maxBound]

-- | A class's metric: @egress.standing.\<class\>@ and the suffix.
standingMetric :: StandingClass -> Text -> Text
standingMetric c suffix = "egress.standing." <> pack (standingClassName c) <> suffix

instance MetaTrace (TraceEgressStanding addr) where
    namespaceFor EgressStandingCounts {}  = Namespace [] ["Counts"]
    namespaceFor EgressStandingChanges {} = Namespace [] ["Changes"]

    severityFor (Namespace _ ["Counts"]) _  = Just Info
    severityFor (Namespace _ ["Changes"]) _ = Just Info
    severityFor _ _                         = Nothing

    documentFor (Namespace _ ["Counts"]) = Just $ mconcat
      [ "Every sweep of the scheduled connections: how many hold each standing at"
      , " the sweep, how many times a connection took each standing since the"
      , " node started, and how many of those holding each standing are a pool's,"
      , " their address one the pools' buckets are shared by. Connections are"
      , " counted, not distinct addresses. A connection is counted for the"
      , " standing it has as it connects, exactly, and for a standing it takes"
      , " later when a sweep sees it there." ]
    documentFor (Namespace _ ["Changes"]) = Just $ mconcat
      [ "The connections a sweep found new, gone, in another standing or in or"
      , " out of a pool since the sweep before, each with its key, its peer, the"
      , " standing it left and the one it took (the same when only its pool"
      , " changed), whether its address is a pool's (of a connection that is gone,"
      , " as the sweep before saw it), how long it held the standing it left (of a"
      , " new connection, how long it is connected) and how long the peer is hot"
      , " upstream (not told of a connection that is gone). What happens between"
      , " two sweeps is not listed." ]
    documentFor _ = Nothing

    metricsDocFor (Namespace _ ["Counts"]) =
      concat [ [ ( standingMetric c ".connections"
                 , "Connections holding the standing at the last sweep: " <> doc <> "." )
               , ( standingMetric c ".entered"
                 , "Times a connection took the standing since the node started: " <> doc <> "." )
               , ( standingMetric c ".pool"
                 , "Connections holding the standing at the last sweep whose address is a pool's: " <> doc <> "." ) ]
             | c <- standingClasses
             , let doc = standingClassDoc c ]
    metricsDocFor _ = []

    allNamespaces = [
        Namespace [] ["Counts"]
      , Namespace [] ["Changes"]
      ]

-- | What a class is.
standingClassDoc :: StandingClass -> Text
standingClassDoc ClassLocalRoot           = "a local root"
standingClassDoc ClassPartner             =
  "a duplex peer hot upstream for the tenure threshold and hot from the remote side"
standingClassDoc ClassTenuredRemoteNotHot =
  "a duplex peer hot upstream for the tenure threshold, not hot from the remote side"
standingClassDoc ClassTenuredOneWay       =
  "a peer hot upstream for the tenure threshold over a connection that is not duplex"
standingClassDoc ClassBelowTenure         = "a peer hot upstream for less than the tenure threshold"
standingClassDoc ClassOther               = "a peer that is not hot upstream"
