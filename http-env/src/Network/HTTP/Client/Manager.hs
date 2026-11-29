{-# LANGUAGE OverloadedStrings #-}

-- | Building blocks for the 'ManagerSettings' of a TLS manager.
module Network.HTTP.Client.Manager
  ( tlsManagerSettingsWithMaxHeaderLength,
    withUserAgent,
  )
where

import Data.ByteString (ByteString)
import Network.HTTP.Client (ManagerSettings (..), managerSetMaxHeaderLength, requestHeaders)
import Network.HTTP.Client.TLS (tlsManagerSettings)

-- | 'tlsManagerSettings', reading response header fields of up to the given
-- number of bytes.
--
-- http-client's own limit is four kilobytes, which some hosts outgrow with a
-- long content-security-policy.
-- Raising it is the only move available, because http-client reads a header
-- field whole before anything else could decide to ignore it.
tlsManagerSettingsWithMaxHeaderLength :: Int -> ManagerSettings
tlsManagerSettingsWithMaxHeaderLength maxHeaderLengthBytes =
  managerSetMaxHeaderLength maxHeaderLengthBytes tlsManagerSettings

-- | The given settings, with every request saying it comes from the given
-- user agent.
--
-- Any User-Agent a request already carries is replaced rather than added to,
-- so that an upstream never sees two.
withUserAgent :: ByteString -> ManagerSettings -> ManagerSettings
withUserAgent userAgent settings =
  settings
    { managerModifyRequest = \request ->
        managerModifyRequest
          settings
          request
            { requestHeaders =
                ("User-Agent", userAgent)
                  : filter ((/= "User-Agent") . fst) (requestHeaders request)
            }
    }
