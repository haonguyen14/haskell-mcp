{-# LANGUAGE OverloadedStrings #-}

module McpTransport (mcpTransport) where

import qualified Data.ByteString as BS
import Data.Text.Encoding (encodeUtf8)
import McpTypes (supportedVersion)
import Network.HTTP.Types (status400, statusCode)
import Network.Wai (Middleware, pathInfo, requestHeaders, requestMethod, responseLBS, responseStatus)
import System.IO (hPutStrLn, stderr)

-- The server implements the initialize-based HTTP transport. A bare 400
-- lets clients probing a newer transport fall back to initialize.
mcpTransport :: Middleware
mcpTransport app req respond | pathInfo req /= ["mcp"] = app req respond
mcpTransport app req respond =
  case version of
    Just v | v /= encodeUtf8 supportedVersion -> finish (responseLBS status400 [] "")
    _ -> app req finish
  where
    version = lookup "MCP-Protocol-Version" (requestHeaders req)
    finish res = do
      hPutStrLn stderr $
        "[http] " ++ show (BS.take 16 (requestMethod req)) ++ " /mcp version="
        ++ maybe "absent" (show . BS.take 32) version
        ++ " status=" ++ show (statusCode (responseStatus res))
      respond res
