{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (unless)
import Data.Aeson (Value, decode, encode, object, (.=))
import Data.Text (Text)
import McpTypes (ServerInfo (..), supportedVersion)
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Types (status200, status400, status404)
import Network.HTTP.Client
import Network.Wai.Handler.Warp (testWithApplication)
import Server

main :: IO ()
main = testWithApplication (initApplication registry) $ \serverPort -> do
  manager <- newManager defaultManagerSettings
  endpoint <- parseRequest ("http://127.0.0.1:" ++ show serverPort ++ "/mcp")
  let envelope = ["jsonrpc" .= ("2.0" :: Text), "id" .= (7 :: Int)]
      send headers rpc params = do
        let body = object (envelope ++ ["method" .= (rpc :: Text), "params" .= (params :: Value)])
            req = endpoint { method = "POST", requestHeaders = ("Content-Type", "application/json") : headers,
                             requestBody = RequestBodyLBS (encode body) }
        httpLbs req manager
      check headers rpc params expected = do
        response <- send headers rpc params
        unless (responseStatus response == status200 &&
                decode (responseBody response) == Just (object (envelope ++ ["result" .= (expected :: Value)]))) $
          fail (show response)
      unsupported = [("MCP-Protocol-Version", "2026-07-28")]
      common = ["instructions" .= instructions, "capabilities" .= object []]
  probe <- send unsupported "server/discover" (object [])
  unless (responseStatus probe == status400 && responseBody probe == "") $
    fail "Expected an empty 400 to trigger legacy initialization"
  check [] "server/discover" (object []) $
    object (common ++ ["supportedVersions" .= [supportedVersion],
                       "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= info]])
  mapM_ (\version -> check [] "initialize" (object ["protocolVersion" .= version]) $
           object (common ++ ["protocolVersion" .= supportedVersion, "serverInfo" .= info]))
        [supportedVersion, "2099-01-01"]
  check [("MCP-Protocol-Version", encodeUtf8 supportedVersion)] "tools/list" (object []) $
    object ["tools" .= ([] :: [Value])]
  metadata <- httpLbs (endpoint { path = "/.well-known/oauth-protected-resource", requestHeaders = unsupported }) manager
  unless (responseStatus metadata == status404) $
    fail "Version validation intercepted OAuth metadata on a server without OAuth"
  where
    info = ServerInfo "test" "Test" "1" "Test server"
    instructions = "Test instructions" :: Text
    registry = MCPRegistry info (const (pure instructions)) [] [] [] Nothing
