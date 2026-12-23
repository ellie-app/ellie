module Network.HTTP.Client.TLS
  ( tlsManagerSettings
  )
  where


import Network.HTTP.Client (ManagerSettings, defaultManagerSettings)


tlsManagerSettings :: ManagerSettings
tlsManagerSettings =
  defaultManagerSettings
