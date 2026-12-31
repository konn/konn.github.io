{-# LANGUAGE DeriveAnyClass, DeriveDataTypeable, DeriveGeneric           #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving              #-}
{-# LANGUAGE NoMonomorphismRestriction, OverloadedStrings, PatternGuards #-}
{-# LANGUAGE QuasiQuotes                                                 #-}

module Settings where

import           Control.Applicative      (empty, (<|>))
import qualified Data.Aeson.KeyMap        as KM
import           Data.Default             (Default (..))
import           Data.Foldable            (asum, toList)
import           Data.HashMap.Strict      (HashMap)
import qualified Data.HashMap.Strict      as HM
import           Data.Store               (Store)
import qualified Data.Text                as T
import           Data.Typeable            (Typeable)
import           Data.Yaml
import           GHC.Generics             (Generic)
import           Instances                ()
import qualified Text.Megaparsec          as MP
import qualified Text.Mustache            as Mus
import           Text.Mustache.Compile.TH (mustache)
import           Web.Sake

data Scheme = Scheme
  { prefix  :: T.Text
  , postfix :: Maybe T.Text
  }
  deriving (Typeable, Read, Show, Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON, Store)

instance Writable Scheme where
  writeTo_ = defaultYamlWriteTo_

newtype Schemes = Schemes
  { getSchemes :: HashMap T.Text Scheme
  }
  deriving (Typeable, Show, Eq, Generic)
  deriving newtype (FromJSON, ToJSON, Store)

instance Default Schemes where
  def = Schemes HM.empty

instance Readable Schemes where
  readFrom_ = defaultYamlReadFrom_

newtype NavBar = NavBar {runNavBar :: [(T.Text, String)]}
  deriving (Typeable, Generic)
  deriving newtype (Store)

instance Readable NavBar where
  readFrom_ = defaultYamlReadFrom_

instance FromJSON NavBar where
  parseJSON = withArray "nav array" $ \vs -> NavBar <$> mapM p (toList vs)
    where
      p (Object d) | [(k, v)] <- HM.toList $ KM.toHashMapText d = (,) k <$> parseJSON v
      p _ = empty

instance Default NavBar where
  def = NavBar [("Home", "/")]

data Card = Card
  { template :: Mus.Template
  , gather   :: Bool
  }
  deriving (Show, Eq, Ord, Generic, Store)

instance FromJSON Card where
  parseJSON val =
    withText "Template String" (fmap (flip Card False) . fromMus) val
      <|> withObject
        "Template Dict"
        ( \obj ->
            Card <$> (fromMus =<< obj .: "template")
              <*> obj .: "gather"
        )
        val
    where
      fromMus txt =
        either
          (fail . MP.errorBundlePretty)
          return
          $ Mus.compileMustacheText "url" txt

data Cards = Cards
  { cardDic     :: HashMap T.Text Card
  , defaultCard :: Card
  }
  deriving (Show, Eq, Generic, Store)

instance FromJSON Cards where
  parseJSON = withObject "Card dictionary" $ \dic0 -> do
    dic <- mapM parseJSON dic0
    d <- asum $ return <$> KM.lookup "*" dic
    return $ Cards (HM.delete "*" $ KM.toHashMapText dic) d

instance Readable Cards where
  readFrom_ = defaultYamlReadFrom_

instance Default Cards where
  def = Cards mempty $ Card [mustache|//hatenablog-parts.com/embed?url={{url}}|] False

data AmazonCard = AmazonCard
  { amazonTitle :: Maybe T.Text
  , amazonImage :: Maybe T.Text
  }
  deriving (Show, Eq, Ord, Generic, Store)

instance FromJSON AmazonCard where
  parseJSON = withObject "AmazonCard" $ \obj ->
    AmazonCard <$> obj .:? "title" <*> obj .:? "image"

instance ToJSON AmazonCard where
  toJSON AmazonCard {amazonTitle = t, amazonImage = img} =
    object $
      ["title" .= x | Just x <- [t]]
        <> ["image" .= x | Just x <- [img]]

instance Default AmazonCard where
  def = AmazonCard Nothing Nothing

instance Readable AmazonCard where
  readFrom_ = defaultYamlReadFrom_

instance Writable AmazonCard where
  writeTo_ = defaultYamlWriteTo_

data SpotifyCard = SpotifyCard
  { spotifyEmbedPath :: T.Text
  , spotifyHeight    :: Int
  }
  deriving (Show, Eq, Ord, Generic, Store)

instance FromJSON SpotifyCard where
  parseJSON = withObject "SpotifyCard" $ \obj ->
    SpotifyCard <$> obj .: "embedPath" <*> obj .: "height"

instance ToJSON SpotifyCard where
  toJSON SpotifyCard {spotifyEmbedPath = ep, spotifyHeight = h} =
    object ["embedPath" .= ep, "height" .= h]

instance Default SpotifyCard where
  def = SpotifyCard "" 152

instance Readable SpotifyCard where
  readFrom_ = defaultYamlReadFrom_

instance Writable SpotifyCard where
  writeTo_ = defaultYamlWriteTo_
