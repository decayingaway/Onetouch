{-# LANGUAGE OverloadedStrings #-}

-- | Navigation bar component
module Views.Components.Navbar
  ( navbar
  ) where

import Lucid
import Data.Text (Text)

import Views.Htmx

-- | Navigation bar with optional user info
navbar :: Maybe Text -> Html ()
navbar maybeUser = nav_ [class_ "bg-blue-600 text-white shadow-lg"] $ do
  div_ [class_ "container mx-auto px-4"] $ do
    div_ [class_ "flex items-center justify-between h-16"] $ do
      -- Logo/Brand
      a_ [href_ "/", class_ "font-bold text-xl"] "One Touch Claims"

      -- Navigation links
      div_ [class_ "flex items-center space-x-4"] $ do
        case maybeUser of
          Nothing -> do
            a_ [href_ "/login", class_ "hover:underline"] "Login"

          Just userName -> do
            a_ [href_ "/dashboard", class_ "hover:underline"] "Dashboard"
            a_ [href_ "/claims", class_ "hover:underline"] "Claims"
            span_ [class_ "px-4"] $ toHtml userName
            button_
              [ hxPost_ "/auth/logout"
              , hxTarget_ "body"
              , hxSwap_ "outerHTML"
              , class_ "bg-blue-700 hover:bg-blue-800 px-3 py-1 rounded"
              ]
              "Logout"
