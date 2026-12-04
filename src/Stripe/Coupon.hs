{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Stripe.Coupon where

import Data.Aeson
import Data.Aeson.Helpers
import Data.GenValidity
import Data.GenValidity.Text ()
import qualified Data.Text as T
import qualified Database.PostgreSQL.Simple.FromField as PG
import qualified Database.PostgreSQL.Simple.ToField as PG
import qualified Database.SQLite.Simple.FromField as SQL
import qualified Database.SQLite.Simple.ToField as SQL
import Relude
import Servant

-- | The ID of a Coupon.
--
-- <https://docs.stripe.com/api/coupons/object#coupon_object-id>
newtype CouponID = CouponID {unCouponID :: Text}
  deriving (Generic, Show, Eq)
  deriving newtype (ToJSON, FromJSON)
  deriving newtype (ToHttpApiData, FromHttpApiData)
  deriving newtype (PG.ToField, PG.FromField)
  deriving newtype (SQL.ToField, SQL.FromField)

instance GenValid CouponID where
  genValid = CouponID . ("co_" <>) <$> genValid
  shrinkValid (CouponID t) =
    [CouponID s | s <- shrinkValid t, "co_" `T.isPrefixOf` s]

instance Validity CouponID

-- | Coupon details embedded in a Promotion Code.
--
-- <https://docs.stripe.com/api/coupons/object>
data Coupon = Coupon
  { couponPercentOff :: Maybe Int,
    couponAmountOff :: Maybe Int,
    couponCurrency :: Maybe Text,
    couponName :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON Coupon where
  parseJSON = genericParseJSON $ customOptionsSnake "Coupon"
