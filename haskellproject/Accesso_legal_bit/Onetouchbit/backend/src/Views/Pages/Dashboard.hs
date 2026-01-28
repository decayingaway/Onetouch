{-# LANGUAGE OverloadedStrings #-}

-- | Dashboard page
module Views.Pages.Dashboard
  ( dashboardPage
  , statsCard
  ) where

import Lucid
import Data.Text (Text)

import Views.Layout (layoutWithNav)
import Views.Htmx

-- | Dashboard page for authenticated users
dashboardPage :: Text -> Int -> Int -> Int -> Html ()
dashboardPage userName totalClaims pendingClaims approvedClaims =
  layoutWithNav "Dashboard" (Just userName) $ do
    -- Welcome header
    h1_ [class_ "text-3xl font-bold text-gray-800 mb-6"] $ do
      "Welcome back, "
      toHtml userName

    -- Stats cards
    div_ [class_ "grid grid-cols-1 md:grid-cols-3 gap-6 mb-8"] $ do
      statsCard "Total Claims" (show totalClaims) "blue"
      statsCard "Pending Review" (show pendingClaims) "yellow"
      statsCard "Approved" (show approvedClaims) "green"

    -- Quick actions
    div_ [class_ "bg-white rounded-lg shadow p-6 mb-8"] $ do
      h2_ [class_ "text-xl font-semibold mb-4"] "Quick Actions"
      div_ [class_ "flex space-x-4"] $ do
        a_
          [ href_ "/claims/new"
          , class_ "bg-blue-600 text-white px-4 py-2 rounded hover:bg-blue-700"
          ]
          "New Claim"
        a_
          [ href_ "/claims"
          , class_ "bg-gray-200 text-gray-800 px-4 py-2 rounded hover:bg-gray-300"
          ]
          "View All Claims"

    -- Recent claims (loaded via HTMX)
    div_ [class_ "bg-white rounded-lg shadow p-6"] $ do
      h2_ [class_ "text-xl font-semibold mb-4"] "Recent Claims"
      div_
        [ id_ "recent-claims"
        , hxGet_ "/claims/recent"
        , hxTrigger_ "load"
        , hxSwap_ "innerHTML"
        ]
        $ do
          -- Loading indicator
          div_ [class_ "animate-pulse"] $ do
            div_ [class_ "h-4 bg-gray-200 rounded w-3/4 mb-2"] ""
            div_ [class_ "h-4 bg-gray-200 rounded w-1/2"] ""

-- | Stats card component
statsCard :: Text -> String -> Text -> Html ()
statsCard title value color = do
  let bgColor = "bg-" <> color <> "-100"
      textColor = "text-" <> color <> "-800"
  div_ [class_ $ "rounded-lg p-6 " <> bgColor] $ do
    h3_ [class_ "text-sm font-medium text-gray-600"] $ toHtml title
    p_ [class_ $ "text-3xl font-bold mt-2 " <> textColor] $ toHtml value
