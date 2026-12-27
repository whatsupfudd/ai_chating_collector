{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module S3.Types
  ( S3Config (..)
  , S3Conn (..)
  , defaultS3Conf
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import qualified Network.Minio as Mn

data S3Config = S3Config
  { user :: Text
  , passwd :: Text
  , host :: Text
  , region :: Text
  , bucket :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data S3Conn = S3Conn
  { bucketCn :: Text
  , credentialsCn :: Mn.CredentialValue
  , connInfoCn :: Mn.ConnectInfo
  }

defaultS3Conf :: S3Config
defaultS3Conf =
  S3Config
    { user = "minioadmin"
    , passwd = "minioadmin"
    , host = "http://localhost:9000"
    , region = "us-east-1"
    , bucket = "fudd-ai-chats"
    }
