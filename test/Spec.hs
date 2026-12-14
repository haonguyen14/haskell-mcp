{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (unless)
import Data.Aeson (Value, decode, encode, object, (.=))
import Data.Text (Text)
import McpTypes (ServerInfo (..), supportedVersion)
import Network.HTTP.Client
import Network.Wai.Handler.Warp (testWithApplication)
import Server

main :: IO ()
main = testWithApplication (initApplication registry) $ \serverPort -> do
  manager <- newManager defaultManagerSettings
  endpoint <- parseRequest ("http://127.0.0.1:" ++ show serverPort ++ "/mcp")
  let check :: Text -> Value -> Value -> IO ()
      check rpc params expected = do
        let envelope = ["jsonrpc" .= ("2.0" :: Text), "id" .= (7 :: Int)]
            body = object (envelope ++ ["method" .= rpc, "params" .= params])
            req = endpoint { method = "POST", requestHeaders = [("Content-Type", "application/json")],
                             requestBody = RequestBodyLBS (encode body) }
        response <- httpLbs req manager
        unless (decode (responseBody response) == Just (object (envelope ++ ["result" .= expected]))) $
          fail (show (responseBody response))
      common = ["instructions" .= instructions, "capabilities" .= object []]
  check "server/discover" (object []) $
    object (common ++ ["supportedVersions" .= [supportedVersion],
                       "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= info]])
  mapM_ (\version -> check "initialize" (object ["protocolVersion" .= version]) $
           object (common ++ ["protocolVersion" .= supportedVersion, "serverInfo" .= info]))
        [supportedVersion, "2099-01-01"]
  where
    info = ServerInfo "test" "Test" "1" "Test server"
    instructions = "Test instructions" :: Text
    registry = MCPRegistry info (const (pure instructions)) [] [] [] Nothing
