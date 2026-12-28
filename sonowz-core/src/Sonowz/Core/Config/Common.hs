module Sonowz.Core.Config.Common
  ( pWarpPort,
    pPGSConnectInfo,
  )
where

import Database.PostgreSQL.Simple (ConnectInfo (..), defaultConnectInfo)
import Network.Wai.Handler.Warp (Port)
import OptEnvConf
import Sonowz.Core.Imports

pWarpPort :: Parser Port
pWarpPort =
  checkEither (\port -> if 0 < port && port < 90000 then Right port else Left "Invalid port number!")
    $ setting
      [ help "Port number for the web server",
        reader auto,
        long "port",
        short 'p',
        option,
        metavar "PORT",
        value 80
      ]

pPGSConnectInfo :: Parser ConnectInfo
pPGSConnectInfo = do
  connectHost <-
    setting
      [ help "PostgreSQL host",
        reader str,
        long "pghost",
        short 'h',
        option,
        env "PGHOST",
        metavar "PGHOST",
        value defaultConnectInfo.connectHost
      ]
  connectPort <-
    setting
      [ help "PostgreSQL port",
        reader auto,
        long "pgport",
        short 'P',
        option,
        env "PGPORT",
        metavar "PGPORT",
        value defaultConnectInfo.connectPort
      ]
  connectUser <-
    setting
      [ help "PostgreSQL user",
        reader str,
        long "pguser",
        short 'u',
        option,
        env "PGUSER",
        metavar "PGUSER",
        value defaultConnectInfo.connectUser
      ]
  connectPassword <-
    setting
      [ help "PostgreSQL password",
        reader str,
        long "pgpasswd",
        short 'w',
        option,
        env "PGPASSWD",
        metavar "PGPASSWD"
      ]
  connectDatabase <-
    setting
      [ help "PostgreSQL database name",
        reader str,
        long "pgdatabase",
        short 'd',
        option,
        env "PGDATABASE",
        metavar "PGDATABASE",
        value defaultConnectInfo.connectDatabase
      ]
  pure $ ConnectInfo connectHost connectPort connectUser connectPassword connectDatabase
