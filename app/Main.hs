{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Client (client)
import Control.Exception (SomeException, try)
import Control.Monad (when)
import Data.Aeson
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import LoadEnv (loadEnv)
import Network.HTTP.Client (
    Cookie (..),
    CookieJar,
    destroyCookieJar,
    responseCookieJar,
 )
import Network.HTTP.Simple
import Network.WebSockets qualified as WS
import Options.Applicative qualified as A
import System.Environment (lookupEnv)
import System.Exit (die, exitFailure)
import System.IO (Handle, stdout)
import System.Log.Formatter (simpleLogFormatter)
import System.Log.Handler (LogHandler (setFormatter))
import System.Log.Handler.Simple (GenericHandler, streamHandler)
import System.Log.Logger
import Wuss (runSecureClientWith)

data Config = Config
    { cfgHost :: String
    , cfgPort :: Int
    , cfgSecure :: Bool
    }
    deriving (Show)

newtype Args = Args
    { argsAccount :: Int
    }

data Credentials = Credentials
    { username :: String
    , password :: String
    }

localConfig :: Config
localConfig = Config "127.0.0.1" 1212 False

-- TODO: replace host. Left blank for now so I don't accidentally run prod
prodConfig :: Config
prodConfig = Config "" 443 True

setupLogger :: IO Logger
setupLogger = do
    logLevelMaybe <- lookupEnv "LOG_LEVEL"
    logLevel <- case logLevelMaybe of
        Just "DEBUG" -> pure DEBUG
        Just "INFO" -> pure INFO
        Just "NOTICE" -> pure NOTICE
        Just "WARNING" -> pure WARNING
        Just "ERROR" -> pure ERROR
        Just "CRITICAL" -> pure CRITICAL
        Just "ALERT" -> pure ALERT
        Just "EMERGENCY" -> pure EMERGENCY
        Just _ -> die "error: LOG_LEVEL must be one of \"DEBUG\", \"INFO\", \"NOTICE\", \"WARNING\", \"ERROR\", \"CRITICAL\", \"ALERT\" or \"EMERGENCY\" in .env"
        Nothing -> pure WARNING
    handler <- streamHandler stdout DEBUG
    let fmt = simpleLogFormatter "[$time] $prio $loggername: $msg"
    updateGlobalLogger rootLoggerName (setHandlers ([] :: [GenericHandler Handle]))
    updateGlobalLogger "hanab-bot" (setHandlers [setFormatter handler fmt] . setLevel logLevel)

    getLogger "hanab-bot.setup"

argumentParser :: A.Parser Args
argumentParser =
    Args
        <$> A.option
            A.auto
            ( A.long "account"
                <> A.metavar "N"
                <> A.help "Account number to log in with"
            )

getCredentials :: Logger -> Args -> IO Credentials
getCredentials logger Args{..} = do
    let accountStr = show argsAccount
        usernameVar = "HANABI_USERNAME_" ++ accountStr
        passwordVar = "HANABI_PASSWORD_" ++ accountStr
    username <- lookupEnv usernameVar
    password <- lookupEnv passwordVar
    credentials <- case (username, password) of
        (Just user, Just pass) -> pure (Credentials user pass)
        _ ->
            failWith
                logger
                ( "error: "
                    ++ usernameVar
                    ++ " and "
                    ++ passwordVar
                    ++ " must be set in .env"
                )

    logL logger INFO "Credentials loaded."
    return credentials

getConfig :: Logger -> IO Config
getConfig logger = do
    useLocal <- lookupEnv "USE_LOCALHOST"
    cfg <- case useLocal of
        Just "true" -> pure localConfig
        Just "false" -> pure prodConfig
        _ -> failWith logger "error: USE_LOCALHOST must be either \"true\" or \"false\" in .env"

    logL logger INFO ("Config loaded: " ++ show cfg ++ ".")
    return cfg

cookieHeader :: CookieJar -> B.ByteString
cookieHeader jar =
    B.intercalate
        "; "
        [ cookie_name c <> "=" <> cookie_value c
        | c <- destroyCookieJar jar
        ]

loginReq :: Config -> Credentials -> Request
loginReq Config{..} Credentials{..} =
    setRequestMethod "POST"
        $ setRequestHost (B8.pack cfgHost)
        $ setRequestPath "/login"
        $ setRequestBodyURLEncoded
            [ ("username", B8.pack username)
            , ("password", B8.pack password)
            , ("client", "bot")
            , ("createAccount", "false")
            ]
        $ setRequestSecure cfgSecure
        $ setRequestPort
            cfgPort
            defaultRequest

login :: Logger -> Config -> Credentials -> IO CookieJar
login logger cfg credentials = do
    result <-
        try (httpJSON (loginReq cfg credentials)) ::
            IO (Either SomeException (Response Value))
    response <-
        either
            (\err -> failWith logger ("Login request failed: " ++ show err))
            pure
            result

    let status = getResponseStatusCode response
        body = getResponseBody response

    when (status < 200 || status >= 300) $ do
        failWith logger ("Login failed: " ++ show status ++ ": " ++ show body ++ ".")

    logL logger INFO ("Login succeeded: " ++ show status ++ ": " ++ show body)

    let jar = responseCookieJar response
    when (null $ destroyCookieJar jar) $ do
        failWith logger "No cookies found in the login response."

    pure jar

connect :: Config -> CookieJar -> WS.ClientApp a -> IO a
connect cfg jar app
    | cfgSecure cfg = runSecureClientWith host (fromIntegral port) path opts hdrs app
    | otherwise = WS.runClientWith host port path opts hdrs app
  where
    host = cfgHost cfg
    port = cfgPort cfg
    path = "/ws?client=bot"
    opts = WS.defaultConnectionOptions
    hdrs = [("Cookie", cookieHeader jar)]

failWith :: Logger -> String -> IO a
failWith logger msg = do
    logL logger CRITICAL msg
    exitFailure

main :: IO ()
main = do
    loadEnv
    logger <- setupLogger
    args <-
        A.execParser $
            A.info
                (argumentParser A.<**> A.helper)
                ( A.fullDesc
                    <> A.progDesc "Run the bot"
                )
    credentials <- getCredentials logger args
    cfg <- getConfig logger
    jar <- login logger cfg credentials
    logL logger INFO ("Attempting to log in to the server at " ++ cfgHost cfg ++ ".")
    connect cfg jar client
