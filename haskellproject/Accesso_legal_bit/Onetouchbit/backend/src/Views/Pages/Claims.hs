{-# LANGUAGE OverloadedStrings #-}

-- | Claims pages and components
module Views.Pages.Claims
  ( claimsListPage
  , claimDetailPage
  , newClaimPage
  , claimsTable
  , claimRow
  ) where

import Lucid
import Data.Text (Text)
import qualified Data.Text as T

import Views.Layout (layoutWithNav)
import Views.Htmx

-- | Claims list page
claimsListPage :: Text -> Html () -> Html ()
claimsListPage userName claimsContent =
  layoutWithNav "Claims" (Just userName) $ do
    -- Header with action button
    div_ [class_ "flex justify-between items-center mb-6"] $ do
      h1_ [class_ "text-3xl font-bold text-gray-800"] "Your Claims"
      a_
        [ href_ "/claims/new"
        , class_ "bg-blue-600 text-white px-4 py-2 rounded hover:bg-blue-700"
        ]
        "New Claim"

    -- Claims table container
    div_ [class_ "bg-white rounded-lg shadow overflow-hidden"] $ do
      claimsContent

-- | Claims table component
claimsTable :: [Html ()] -> Html ()
claimsTable rows = do
  table_ [class_ "min-w-full divide-y divide-gray-200"] $ do
    thead_ [class_ "bg-gray-50"] $ do
      tr_ $ do
        th_ [class_ "px-6 py-3 text-left text-xs font-medium text-gray-500 uppercase tracking-wider"] "ID"
        th_ [class_ "px-6 py-3 text-left text-xs font-medium text-gray-500 uppercase tracking-wider"] "Type"
        th_ [class_ "px-6 py-3 text-left text-xs font-medium text-gray-500 uppercase tracking-wider"] "Status"
        th_ [class_ "px-6 py-3 text-left text-xs font-medium text-gray-500 uppercase tracking-wider"] "Created"
        th_ [class_ "px-6 py-3 text-left text-xs font-medium text-gray-500 uppercase tracking-wider"] "Actions"
    tbody_ [class_ "bg-white divide-y divide-gray-200", id_ "claims-tbody"] $ do
      sequence_ rows

-- | Single claim row
claimRow :: Text -> Text -> Text -> Text -> Html ()
claimRow claimId claimType status created = do
  tr_ $ do
    td_ [class_ "px-6 py-4 whitespace-nowrap text-sm font-medium text-gray-900"] $
      toHtml $ T.take 8 claimId <> "..."
    td_ [class_ "px-6 py-4 whitespace-nowrap text-sm text-gray-500"] $
      toHtml claimType
    td_ [class_ "px-6 py-4 whitespace-nowrap"] $
      statusBadge status
    td_ [class_ "px-6 py-4 whitespace-nowrap text-sm text-gray-500"] $
      toHtml created
    td_ [class_ "px-6 py-4 whitespace-nowrap text-sm font-medium"] $ do
      a_
        [ href_ $ "/claims/" <> claimId
        , class_ "text-blue-600 hover:text-blue-900 mr-4"
        ]
        "View"
      button_
        [ hxDelete_ $ "/claims/" <> claimId
        , hxTarget_ "closest tr"
        , hxSwap_ "outerHTML"
        , hxConfirm_ "Are you sure you want to delete this claim?"
        , class_ "text-red-600 hover:text-red-900"
        ]
        "Delete"

-- | Status badge component
statusBadge :: Text -> Html ()
statusBadge status = do
  let (bgColor, textColor) = case status of
        "draft" -> ("bg-gray-100", "text-gray-800")
        "submitted" -> ("bg-blue-100", "text-blue-800")
        "under_review" -> ("bg-yellow-100", "text-yellow-800")
        "approved" -> ("bg-green-100", "text-green-800")
        "denied" -> ("bg-red-100", "text-red-800")
        _ -> ("bg-gray-100", "text-gray-800")
  span_ [class_ $ "px-2 inline-flex text-xs leading-5 font-semibold rounded-full " <> bgColor <> " " <> textColor] $
    toHtml status

-- | New claim form page
newClaimPage :: Text -> Html ()
newClaimPage userName =
  layoutWithNav "New Claim" (Just userName) $ do
    div_ [class_ "max-w-2xl mx-auto"] $ do
      h1_ [class_ "text-3xl font-bold text-gray-800 mb-6"] "File New Claim"

      form_
        [ hxPost_ "/claims"
        , hxTarget_ "#form-result"
        , hxSwap_ "innerHTML"
        , class_ "bg-white rounded-lg shadow p-6 space-y-6"
        ] $ do

        -- Claim type
        div_ $ do
          label_ [for_ "claimType", class_ "block text-sm font-medium text-gray-700"] "Claim Type"
          select_
            [ name_ "claimType"
            , id_ "claimType"
            , required_ ""
            , class_ "mt-1 block w-full px-3 py-2 border border-gray-300 rounded-md shadow-sm focus:ring-blue-500 focus:border-blue-500"
            ] $ do
              option_ [value_ ""] "Select type..."
              option_ [value_ "injury"] "Personal Injury"
              option_ [value_ "property"] "Property Damage"
              option_ [value_ "medical"] "Medical Expenses"
              option_ [value_ "other"] "Other"

        -- Description
        div_ $ do
          label_ [for_ "description", class_ "block text-sm font-medium text-gray-700"] "Description"
          textarea_
            [ name_ "description"
            , id_ "description"
            , rows_ "4"
            , required_ ""
            , class_ "mt-1 block w-full px-3 py-2 border border-gray-300 rounded-md shadow-sm focus:ring-blue-500 focus:border-blue-500"
            , placeholder_ "Describe your claim..."
            ]
            ""

        -- Date of incident
        div_ $ do
          label_ [for_ "incidentDate", class_ "block text-sm font-medium text-gray-700"] "Date of Incident"
          input_
            [ type_ "date"
            , name_ "incidentDate"
            , id_ "incidentDate"
            , required_ ""
            , class_ "mt-1 block w-full px-3 py-2 border border-gray-300 rounded-md shadow-sm focus:ring-blue-500 focus:border-blue-500"
            ]

        -- Submit
        div_ [class_ "flex justify-end space-x-4"] $ do
          a_
            [ href_ "/claims"
            , class_ "px-4 py-2 border border-gray-300 rounded-md text-gray-700 hover:bg-gray-50"
            ]
            "Cancel"
          button_
            [ type_ "submit"
            , class_ "px-4 py-2 bg-blue-600 text-white rounded-md hover:bg-blue-700"
            ]
            "Submit Claim"

      -- Result area
      div_ [id_ "form-result", class_ "mt-4"] ""

-- | Claim detail page
claimDetailPage :: Text -> Text -> Text -> Text -> Text -> Text -> Html ()
claimDetailPage userName claimId claimType status description created =
  layoutWithNav ("Claim " <> T.take 8 claimId) (Just userName) $ do
    -- Back link
    a_
      [ href_ "/claims"
      , class_ "text-blue-600 hover:underline mb-4 inline-block"
      ]
      "< Back to Claims"

    div_ [class_ "bg-white rounded-lg shadow p-6"] $ do
      -- Header
      div_ [class_ "flex justify-between items-start mb-6"] $ do
        div_ $ do
          h1_ [class_ "text-2xl font-bold text-gray-800"] $ toHtml $ "Claim #" <> T.take 8 claimId
          p_ [class_ "text-gray-500 mt-1"] $ toHtml $ "Created: " <> created
        statusBadge status

      -- Details
      div_ [class_ "grid grid-cols-2 gap-6 mb-6"] $ do
        div_ $ do
          h3_ [class_ "text-sm font-medium text-gray-500"] "Type"
          p_ [class_ "mt-1 text-lg"] $ toHtml claimType
        div_ $ do
          h3_ [class_ "text-sm font-medium text-gray-500"] "Status"
          p_ [class_ "mt-1"] $ statusBadge status

      -- Description
      div_ [class_ "mb-6"] $ do
        h3_ [class_ "text-sm font-medium text-gray-500 mb-2"] "Description"
        p_ [class_ "text-gray-800 bg-gray-50 p-4 rounded"] $ toHtml description

      -- Evidence section (placeholder for HTMX loading)
      div_ [class_ "mb-6"] $ do
        h3_ [class_ "text-sm font-medium text-gray-500 mb-2"] "Evidence"
        div_
          [ id_ "evidence-list"
          , hxGet_ $ "/claims/" <> claimId <> "/evidence"
          , hxTrigger_ "load"
          ]
          "Loading..."

      -- Actions
      when (status == "draft") $ do
        div_ [class_ "flex space-x-4"] $ do
          button_
            [ hxPost_ $ "/claims/" <> claimId <> "/submit"
            , hxTarget_ "body"
            , class_ "px-4 py-2 bg-green-600 text-white rounded hover:bg-green-700"
            ]
            "Submit Claim"
          button_
            [ hxDelete_ $ "/claims/" <> claimId
            , hxConfirm_ "Are you sure?"
            , class_ "px-4 py-2 bg-red-600 text-white rounded hover:bg-red-700"
            ]
            "Delete"

-- Helper
when :: Bool -> Html () -> Html ()
when True h = h
when False _ = pure ()
