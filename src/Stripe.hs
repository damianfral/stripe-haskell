{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Stripe where

import Data.Generics.Product (HasType (..))
import Relude
import Servant
import Servant.Client
import Stripe.Auth
import Stripe.Checkout
import Stripe.Customer
import Stripe.Price
import Stripe.Product
import Stripe.PromotionCode
import Stripe.Subscription

type StripeAPI =
  StripeCheckoutAPI
    :<|> StripeCustomersAPI
    :<|> StripeSubscriptionsAPI
    :<|> StripeProductsAPI
    :<|> StripePricesAPI
    :<|> StripePromotionCodesAPI

stripeAPI :: Proxy StripeAPI
stripeAPI = Proxy

newtype StripeEnv = StripeEnv {unStripeEnv :: ClientEnv} deriving (Generic)

createStripeCheckoutSessionClient ::
  StripeAPIKey -> CreateCheckoutSession -> ClientM CheckoutSession
createStripeCustomerClient ::
  StripeAPIKey -> CreateCustomer -> ClientM StripeCustomer
createStripeSubscriptionClient ::
  StripeAPIKey -> CreateSubscription -> ClientM StripeSubscription
deleteStripeSubscriptionClient ::
  StripeAPIKey -> StripeSubscriptionID -> ClientM StripeSubscription
createStripeProductClient ::
  StripeAPIKey -> CreateProduct -> ClientM StripeProduct
getStripeProductClient ::
  StripeAPIKey -> StripeProductID -> ClientM StripeProduct
createStripePriceClient ::
  StripeAPIKey -> CreatePrice -> ClientM StripePrice
getStripePriceClient ::
  StripeAPIKey -> StripePriceID -> ClientM StripePrice
listPromotionCodesClient' ::
  Maybe StripeAPIKey ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Text ->
  ClientM PromotionCodeList
( createStripeCheckoutSessionClient
    :<|> createStripeCustomerClient
    :<|> (createStripeSubscriptionClient :<|> deleteStripeSubscriptionClient)
    :<|> (createStripeProductClient :<|> getStripeProductClient)
    :<|> (createStripePriceClient :<|> getStripePriceClient)
    :<|> listPromotionCodesClient'
  ) = client stripeAPI

newtype StripeError = StripeError {unStripeError :: ClientError}
  deriving (Generic, Show)

-- | Create a stripe checkout session
--
-- <https://docs.stripe.com/api/checkout/sessions/create>
createStripeCheckoutSession ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  CreateCheckoutSession ->
  m (Either StripeError CheckoutSession)
createStripeCheckoutSession params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (createStripeCheckoutSessionClient auth params) env

-- | Create a stripe subscription
--
-- <https://docs.stripe.com/api/subscriptions/create>
createStripeSubscription ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  CreateSubscription ->
  m (Either StripeError StripeSubscription)
createStripeSubscription params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (createStripeSubscriptionClient auth params) env

-- | Delete a stripe subscription
--
-- <https://docs.stripe.com/api/subscriptions/delete>
deleteStripeSubscription ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  StripeSubscriptionID ->
  m (Either StripeError StripeSubscription)
deleteStripeSubscription params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (deleteStripeSubscriptionClient auth params) env

-- | Create a stripe customer
--
-- <https://docs.stripe.com/api/customers/create>
createStripeCustomer ::
  ( MonadIO m,
    MonadReader r m,
    HasType StripeEnv r,
    HasType StripeAPIKey r
  ) =>
  CreateCustomer ->
  m (Either StripeError StripeCustomer)
createStripeCustomer params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (createStripeCustomerClient auth params) env

-- | Create a stripe product
--
-- <https://docs.stripe.com/api/products/create>
createStripeProduct ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  CreateProduct ->
  m (Either StripeError StripeProduct)
createStripeProduct params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (createStripeProductClient auth params) env

-- | Get a stripe product
--
-- <https://docs.stripe.com/api/products/retrieve>
getStripeProduct ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  StripeProductID ->
  m (Either StripeError StripeProduct)
getStripeProduct pid = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (getStripeProductClient auth pid) env

-- | Create a stripe price
--
-- <https://docs.stripe.com/api/prices/create>
createStripePrice ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  CreatePrice ->
  m (Either StripeError StripePrice)
createStripePrice params = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (createStripePriceClient auth params) env

-- | Get a stripe price
--
-- <https://docs.stripe.com/api/prices/retrieve>
getStripePrice ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  StripePriceID ->
  m (Either StripeError StripePrice)
getStripePrice pid = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (getStripePriceClient auth pid) env

withStripeAuth ::
  ( MonadReader r m,
    HasType StripeEnv r,
    HasType StripeAPIKey r
  ) =>
  ((ClientEnv, StripeAPIKey) -> m (Either ClientError c)) ->
  m (Either StripeError c)
withStripeAuth f = do
  StripeEnv env <- asks getTyped
  StripeAPIKey apiKey <- asks getTyped
  -- Tricky
  let auth = StripeAPIKey $ "Bearer " <> apiKey
  first StripeError <$> curry f env auth

-- | List promotion codes
--
-- <https://docs.stripe.com/api/promotion_codes/list>
listPromotionCodes ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  Maybe Text ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Text ->
  m (Either StripeError PromotionCodeList)
listPromotionCodes code active limit expand = withStripeAuth $ \(env, auth) ->
  liftIO $ runClientM (listPromotionCodesClient' (Just auth) code active limit expand) env

-- | Look up an active promotion code by its customer-facing code.
--
-- Expands `data.coupon` so discount details are available.
--
-- <https://docs.stripe.com/api/promotion_codes/list>
lookupPromotionCode ::
  (MonadReader r m, HasType StripeEnv r, HasType StripeAPIKey r, MonadIO m) =>
  Text ->
  m (Either StripeError (Maybe PromotionCode))
lookupPromotionCode code = do
  res <- listPromotionCodes (Just code) (Just True) (Just 1) (Just "data.promotion.coupon")
  pure $ case res of
    Left e -> Left e
    Right (PromotionCodeList (p : _)) -> Right (Just p)
    Right (PromotionCodeList []) -> Right Nothing
