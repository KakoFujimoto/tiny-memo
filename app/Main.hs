{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Main (main) where

import Network.Wai
  ( Application
  , responseLBS
  , pathInfo
  , requestMethod
  , strictRequestBody
  )
import Network.HTTP.Types
  ( status200
  , status404
  , status400
  , methodGet
  , methodPost
  )
import Network.Wai.Handler.Warp (run)

import Data.Aeson (ToJSON, FromJSON, encode, eitherDecode)
import GHC.Generics (Generic)
import qualified Data.ByteString.Lazy as BL
import Data.Text (pack)
import Data.Text.Encoding (encodeUtf8)

data Memo = Memo
  { memoId  :: Int
  , content :: String
  }
  deriving (Show, Generic)

instance ToJSON Memo
instance FromJSON Memo

sampleMemos :: [Memo]
sampleMemos =
  [ Memo 1 "Learn Haskell"
  , Memo 2 "Build tiny memo API"
  ]

app :: Application
app req respond =
  case (requestMethod req, pathInfo req) of

    (methodGet, []) ->
      respond $
        responseLBS
          status200
          [("Content-Type", "text/plain; charset=utf-8")]
          "Tiny Memo API"

    (methodGet, ["memos"]) ->
      respond $
        responseLBS
          status200
          [("Content-Type", "application/json")]
          (encode sampleMemos)

    (methodPost, ["memos"]) -> do
      body <- strictRequestBody req
      case eitherDecode body of
        Left err ->
          respond $
            responseLBS
              status400
              [("Content-Type", "text/plain; charset=utf-8")]
              (BL.fromStrict $ encodeUtf8 $ pack err)

        Right memo ->
          respond $
            responseLBS
              status200
              [("Content-Type", "application/json")]
              (encode (memo :: Memo))

    _ ->
      respond $
        responseLBS
          status404
          [("Content-Type", "text/plain; charset=utf-8")]
          "Not Found"

main :: IO ()
main = do
  putStrLn "Starting server on http://localhost:8080"
  run 8080 app
