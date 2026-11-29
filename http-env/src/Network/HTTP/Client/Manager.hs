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

-- | 'tlsManagerSettings', reading header fields of up to this many bytes.
tlsManagerSettingsWithMaxHeaderLength :: Int -> ManagerSettings
tlsManagerSettingsWithMaxHeaderLength maxHeaderLengthBytes =
  managerSetMaxHeaderLength maxHeaderLengthBytes tlsManagerSettings

-- | The given settings, replacing every request's User-Agent.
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
