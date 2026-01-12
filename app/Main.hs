{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Network.Wai (Application, responseLBS, pathInfo, requestMethod)
import Network.HTTP.Types (status200, status404, methodGet)
import Network.Wai.Handler.Warp (run)

-- リクエストを受けてレスポンスを返す関数
app :: Application
app req respond =
    case (requestMethod req, pathInfo req) of

        -- GET /
        (methodGet, []) ->
            respond $
                responseLBS
                    status200
                    [("Content-Type", "text/plain; charset=utf-8")]
                    "Tiny Memo API"

        -- GET /memos
        (methodGet, ["memos"]) ->
            respond $
                responseLBS
                    status200
                    [("Content-Type", "text/plain; charset=utf-8")]
                    "No memos yet."

        -- その他
        _ ->
            respond $
                responseLBS
                    status404
                    [("Content-Type", "text/plain; charset=utf-8")]
                    "Not Found"


-- 実行の入り口
main :: IO ()
main = do
  putStrLn "Starting server on http://localhost:8080"
  run 8080 app
