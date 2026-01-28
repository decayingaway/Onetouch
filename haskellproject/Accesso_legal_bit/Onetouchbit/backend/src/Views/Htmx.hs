{-# LANGUAGE OverloadedStrings #-}

-- | HTMX attribute helpers for Lucid2 templates
module Views.Htmx
  ( -- * HTMX Core Attributes
    hxGet_
  , hxPost_
  , hxPut_
  , hxDelete_
  , hxPatch_

    -- * HTMX Targeting
  , hxTarget_
  , hxSwap_
  , hxSelect_

    -- * HTMX Triggers
  , hxTrigger_

    -- * HTMX Indicators
  , hxIndicator_

    -- * HTMX Boosting
  , hxBoost_

    -- * HTMX Headers
  , hxHeaders_

    -- * HTMX Confirmation
  , hxConfirm_

    -- * HTMX Vals
  , hxVals_
  ) where

import Lucid (Attribute, makeAttribute)
import Data.Text (Text)

-- | Core request attributes
hxGet_ :: Text -> Attribute
hxGet_ = makeAttribute "hx-get"

hxPost_ :: Text -> Attribute
hxPost_ = makeAttribute "hx-post"

hxPut_ :: Text -> Attribute
hxPut_ = makeAttribute "hx-put"

hxDelete_ :: Text -> Attribute
hxDelete_ = makeAttribute "hx-delete"

hxPatch_ :: Text -> Attribute
hxPatch_ = makeAttribute "hx-patch"

-- | Targeting attributes
hxTarget_ :: Text -> Attribute
hxTarget_ = makeAttribute "hx-target"

hxSwap_ :: Text -> Attribute
hxSwap_ = makeAttribute "hx-swap"

hxSelect_ :: Text -> Attribute
hxSelect_ = makeAttribute "hx-select"

-- | Trigger attribute
hxTrigger_ :: Text -> Attribute
hxTrigger_ = makeAttribute "hx-trigger"

-- | Loading indicator
hxIndicator_ :: Text -> Attribute
hxIndicator_ = makeAttribute "hx-indicator"

-- | Boost links/forms
hxBoost_ :: Text -> Attribute
hxBoost_ = makeAttribute "hx-boost"

-- | Additional headers
hxHeaders_ :: Text -> Attribute
hxHeaders_ = makeAttribute "hx-headers"

-- | Confirmation dialog
hxConfirm_ :: Text -> Attribute
hxConfirm_ = makeAttribute "hx-confirm"

-- | Additional values to submit
hxVals_ :: Text -> Attribute
hxVals_ = makeAttribute "hx-vals"
