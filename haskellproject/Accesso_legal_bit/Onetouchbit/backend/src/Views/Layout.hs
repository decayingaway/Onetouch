{-# LANGUAGE OverloadedStrings #-}

-- | Base layout template for all pages
module Views.Layout
  ( layout
  , layoutWithNav
  , pageTitle
  ) where

import Lucid
import Data.Text (Text)
import qualified Data.Text as T

import Views.Components.Navbar (navbar)

-- | Generate page title
pageTitle :: Text -> Text
pageTitle subtitle = subtitle <> " | One Touch Claims"

-- | Base HTML layout without navigation (for login, etc.)
layout :: Text -> Html () -> Html ()
layout title content = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    title_ $ toHtml $ pageTitle title

    -- HTMX
    script_ [src_ "/static/htmx.min.js", defer_ ""] ("" :: Text)

    -- Styles
    link_ [rel_ "stylesheet", href_ "/static/styles.css"]

    -- Security headers via meta
    meta_ [httpEquiv_ "X-UA-Compatible", content_ "IE=edge"]

  body_ [class_ "bg-gray-50 min-h-screen"] $ do
    content

-- | Layout with navigation bar (for authenticated pages)
layoutWithNav :: Text -> Maybe Text -> Html () -> Html ()
layoutWithNav title maybeUser content = layout title $ do
  navbar maybeUser
  main_ [class_ "container mx-auto px-4 py-8"] content
