{-# LANGUAGE OverloadedStrings #-}

-- | Login page
module Views.Pages.Login
  ( loginPage
  , loginError
  , loginSuccess
  ) where

import Lucid
import Data.Text (Text)

import Views.Layout (layout)
import Views.Htmx

-- | Full login page
loginPage :: Html ()
loginPage = layout "Login" $ do
  div_ [class_ "min-h-screen flex items-center justify-center"] $ do
    div_ [class_ "bg-white p-8 rounded-lg shadow-md w-full max-w-md"] $ do
      h1_ [class_ "text-2xl font-bold text-center mb-6"] "One Touch Claims"
      p_ [class_ "text-gray-600 text-center mb-6"] "HIPAA-Compliant Claims Processing"

      -- Login form with HTMX
      form_
        [ hxPost_ "/auth/login"
        , hxTarget_ "#login-result"
        , hxSwap_ "innerHTML"
        , class_ "space-y-4"
        ] $ do

        div_ $ do
          label_ [for_ "email", class_ "block text-sm font-medium text-gray-700"] "Email"
          input_
            [ type_ "email"
            , name_ "email"
            , id_ "email"
            , required_ ""
            , class_ "mt-1 block w-full px-3 py-2 border border-gray-300 rounded-md shadow-sm focus:ring-blue-500 focus:border-blue-500"
            , placeholder_ "you@example.com"
            ]

        div_ $ do
          label_ [for_ "password", class_ "block text-sm font-medium text-gray-700"] "Password"
          input_
            [ type_ "password"
            , name_ "password"
            , id_ "password"
            , required_ ""
            , minlength_ "12"
            , class_ "mt-1 block w-full px-3 py-2 border border-gray-300 rounded-md shadow-sm focus:ring-blue-500 focus:border-blue-500"
            , placeholder_ "Minimum 12 characters"
            ]

        button_
          [ type_ "submit"
          , class_ "w-full bg-blue-600 text-white py-2 px-4 rounded-md hover:bg-blue-700 focus:ring-2 focus:ring-blue-500 focus:ring-offset-2"
          ]
          "Sign In"

      -- Result area for HTMX responses
      div_ [id_ "login-result", class_ "mt-4"] ""

      -- Footer
      p_ [class_ "mt-6 text-center text-sm text-gray-500"] $ do
        "Protected by "
        span_ [class_ "font-semibold"] "256-bit encryption"

-- | Login error response (HTMX partial)
loginError :: Text -> Html ()
loginError message = do
  div_ [class_ "bg-red-100 border border-red-400 text-red-700 px-4 py-3 rounded"] $ do
    strong_ "Error: "
    toHtml message

-- | Login success redirect (HTMX partial with redirect)
loginSuccess :: Html ()
loginSuccess = do
  -- HX-Redirect header should be set by the server
  div_ [class_ "bg-green-100 border border-green-400 text-green-700 px-4 py-3 rounded"] $ do
    "Login successful! Redirecting..."
