{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Stripe.PromotionCode where

import Data.Aeson
import Data.Aeson.Helpers
import qualified Data.Aeson.KeyMap as KeyMap
import Data.GenValidity
import Data.GenValidity.Text ()
import qualified Data.Text as T
import qualified Database.PostgreSQL.Simple.FromField as PG
import qualified Database.PostgreSQL.Simple.ToField as PG
import qualified Database.SQLite.Simple.FromField as SQL
import qualified Database.SQLite.Simple.ToField as SQL
import Relude
import Servant
import Servant.Client
import Stripe.Auth
import Stripe.Coupon (Coupon (..), CouponID (..))

-- | The ID of a Promotion Code.
--
-- <https://docs.stripe.com/api/promotion_codes/object#promotion_code_object-id>
newtype PromotionCodeID = PromotionCodeID {unPromotionCodeID :: Text}
  deriving (Generic, Show, Eq)
  deriving newtype (ToJSON, FromJSON)
  deriving newtype (ToHttpApiData, FromHttpApiData)
  deriving newtype (PG.ToField, PG.FromField)
  deriving newtype (SQL.ToField, SQL.FromField)

instance GenValid PromotionCodeID where
  genValid = PromotionCodeID . ("promo_" <>) <$> genValid
  shrinkValid (PromotionCodeID t) =
    [PromotionCodeID s | s <- shrinkValid t, "promo_" `T.isPrefixOf` s]

instance Validity PromotionCodeID

-- | The Promotion Code object.
--
-- <https://docs.stripe.com/api/promotion_codes/object>
data PromotionCode = PromotionCode
  { promotionCodeId :: PromotionCodeID,
    promotionCodeCode :: Text,
    promotionCodeActive :: Bool,
    -- | The ID of the coupon this promotion code refers to.
    promotionCodeCouponId :: Maybe CouponID,
    -- | The coupon attached to this promotion code, when expanded.
    promotionCodeCoupon :: Maybe Coupon
  }
  deriving (Show, Eq, Generic)

instance FromJSON PromotionCode where
  parseJSON = withObject "PromotionCode" $ \o -> do
    promotionCodeId <- o .: "id"
    promotionCodeCode <- o .: "code"
    promotionCodeActive <- o .: "active"
    mTopLevelCoupon <- o .:? "coupon"
    mPromotion <- o .:? "promotion"
    (promotionCodeCouponId, promotionCodeCoupon) <- case mPromotion of
      Nothing -> pure (Nothing, mTopLevelCoupon)
      Just promo -> do
        mCouponVal <- promo .:? "coupon"
        case mCouponVal of
          Nothing -> pure (Nothing, mTopLevelCoupon)
          Just (String cid) -> pure (Just (CouponID cid), mTopLevelCoupon)
          Just (Object cobj) -> do
            c <- parseJSON (Object cobj)
            pure (couponIdFromObject cobj, Just c <|> mTopLevelCoupon)
          Just _ -> pure (Nothing, mTopLevelCoupon)
    pure PromotionCode {..}
    where
      couponIdFromObject cobj =
        case KeyMap.lookup "id" cobj of
          Just (String cid) -> Just (CouponID cid)
          _ -> Nothing

-- | A list of Promotion Codes.
--
-- <https://docs.stripe.com/api/promotion_codes/list>
newtype PromotionCodeList = PromotionCodeList
  { promotionCodeListData :: [PromotionCode]
  }
  deriving (Show, Eq, Generic)

instance FromJSON PromotionCodeList where
  parseJSON = genericParseJSON $ customOptionsSnake "PromotionCodeList"

-- | Stripe API for listing Promotion Codes.
--
-- <https://docs.stripe.com/api/promotion_codes/list>
type StripePromotionCodesAPI =
  "v1"
    :> "promotion_codes"
    :> Header "Authorization" StripeAPIKey
    :> QueryParam "code" Text
    :> QueryParam "active" Bool
    :> QueryParam "limit" Int
    :> QueryParam "expand[]" Text
    :> Get '[JSON] PromotionCodeList

listPromotionCodesClient ::
  Maybe StripeAPIKey ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Text ->
  ClientM PromotionCodeList
listPromotionCodesClient = client (Proxy @StripePromotionCodesAPI)
