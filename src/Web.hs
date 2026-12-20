{-# LANGUAGE CPP #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The web app served by @inven serve@.
module Web
  ( renderInventory
  , ServeMode (..)
  , serveInventory
  , inventoryApp
  , isPublicFile
  , sameOriginOnly
  , securityHeaders
  , maxRequestBytes
  , photoType
  )
where

import Assets (devAsset, iconSprite, webAsset)
import Control.Applicative ((<|>))
import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (bimap)
import Data.Bits (xor, (.|.))
import qualified Data.ByteString.Char8 as DBS
import qualified Data.ByteString.Lazy as DBL
import Data.Char (ord)
import Data.Either (fromRight)
import Data.List (foldl', stripPrefix)
import Data.Maybe
import Data.String (fromString)
import Data.Text (pack)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Time
import Data.Word (Word64)
import Data.Yaml (object, (.=))
import Item
import Lucid
import Lucid.Base (makeAttribute)
import Network.HTTP.Types (badRequest400, forbidden403, hReferer, methodGet, methodHead, notFound404, requestEntityTooLarge413)
import Network.Wai (Application, Middleware, RequestBodyLength (..), requestBodyLength, requestHeaders, requestMethod, responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import Network.Wai.Middleware.AddHeaders (addHeaders)
import Network.Wai.Middleware.HttpAuth (basicAuth)
import Network.Wai.Middleware.RequestSizeLimit (defaultRequestSizeLimitSettings, requestSizeLimitMiddleware, setMaxLengthForRequest)
import Network.Wai.Middleware.Static hiding ((<|>))
import Network.Wai.Parse (FileInfo (..))
import Store
import System.Directory (doesFileExist)
import System.IO (hPutStrLn, stderr)
import Text.Printf
import Text.Read (readMaybe)
import Web.Scotty

-- Serving inventory in web browser

renderInventory :: [Item] -> Html ()
renderInventory items = html_ $ do
  head_ $ do
    title_ "Inventory Overview"
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    link_ [rel_ "stylesheet", href_ "/vendor/parallel-plots.css"]
    link_ [rel_ "stylesheet", href_ "/style.css"]
    script_ [src_ "/vendor/d3.min.js"] ("" :: T.Text)
    script_ [src_ "/vendor/parallel-plots.js"] ("" :: T.Text)
    script_ [src_ "/script.js"] ("" :: T.Text)
    script_ [src_ "/sort.js"] ("" :: T.Text)
  body_ $ do
    toHtmlRaw iconSprite
    header_ [class_ "page-header"] $ do
      h1_ [class_ "page-heading"] "Inventory"
      a_ [href_ "/add", id_ "add-btn", class_ "primary-btn"] $ do
        icon "add"
        "Add item"
    renderOverviewPanel
    div_ [class_ "toolbar"] $ do
      div_ [class_ "search-field"] $ do
        icon "search"
        input_
          [ type_ "search"
          , id_ "search"
          , placeholder_ "Search items, categories, places…"
          , makeAttribute "aria-label" "Search inventory"
          ]
      renderSortControl
      div_ [class_ "filter-status"] $ do
        span_ [id_ "filter-count", role_ "status"] ""
        button_ [type_ "button", id_ "filter-clear", class_ "link-btn", hidden_ "hidden"] "Clear filters"
    div_ [class_ "grid-container"] $ do
      mapM_ renderItem items

{- | Sort order of the item cards: one chip per attribute; clicking the
active chip reverses the order. Applied by sort.js.
-}
renderSortControl :: Html ()
renderSortControl =
  div_ [class_ "sort-bar"] $ do
    span_ [class_ "sort-label", id_ "sort-label"] "Sort by"
    div_ [class_ "sort-chips", role_ "group", makeAttribute "aria-labelledby" "sort-label"] $
      forM_ sortOptions $ \(key, lbl) ->
        button_ [type_ "button", class_ "sort-chip", data_ "sort" key] $ do
          span_ lbl
          span_ [class_ "sort-arrow sort-arrow-up"] (icon "arrow_upward")
          span_ [class_ "sort-arrow sort-arrow-down"] (icon "arrow_downward")
 where
  sortOptions :: [(T.Text, Html ())]
  sortOptions =
    [ ("id", "Added")
    , ("description", "Name")
    , ("category", "Category")
    , ("location", "Location")
    , ("container", "Container")
    , ("date", "Purchased")
    , ("expiry", "Expires")
    , ("value", "Value")
    , ("price", "Price")
    , ("quantity", "Quantity")
    ]

{- | Collapsible overview of all items by category, location, container,
value and dates (parallel sets / coordinates); its filters narrow the item
cards together with the search. Filled by script.js with parallel-plots.js.
-}
renderOverviewPanel :: Html ()
renderOverviewPanel =
  details_ [class_ "overview-panel", id_ "overview-panel"] $ do
    summary_ [class_ "overview-summary"] $ do
      span_ [class_ "overview-summary-chevron"] (icon "chevron_right")
      span_ [class_ "overview-summary-title"] "Overview"
      span_ [class_ "overview-summary-hint"] "Categories, places and containers at a glance"
      span_ [class_ "overview-summary-badge", id_ "overview-badge", hidden_ "hidden"] "Filtered"
    div_ [id_ "overview"] ""

-- | Attributes script.js reads to filter items; absent values are omitted.
itemDataAttributes :: Item -> [Attribute]
itemDataAttributes item =
  [ data_ "id" (T.pack $ show $ itemId item)
  , data_ "date" (isoDay $ date item)
  , data_ "quantity" (T.pack $ show $ quantity item)
  , data_ "description" (T.pack $ description item)
  ]
    ++ catMaybes
      [ data_ "category" . T.pack <$> category item
      , data_ "container" . T.pack <$> container item
      , data_ "location" . T.pack <$> location item
      , data_ "expiry" . isoDay <$> expiry item
      , data_ "value" . T.pack . show <$> value item
      , data_ "price" . T.pack . show <$> price item
      ]
 where
  isoDay = T.pack . formatTime defaultTimeLocale "%Y-%m-%d"

{- | An item card. All cards have the same layout, so that they line up in
the grid: a photo area of fixed proportions (with a placeholder without a
photo), a title of at most two lines, one line with category, location and
container, and the quantity (if more than one) and actions at the bottom.
-}
renderItem :: Item -> Html ()
renderItem item =
  article_ (class_ "grid-item" : itemDataAttributes item) $ do
    div_ [class_ "card-media"] $
      case photo item of
        Just name -> do
          img_ [src_ (T.pack ("/photos/" ++ name)), alt_ "", class_ "item-image", loading_ "lazy"]
          span_ [class_ "card-media-placeholder"] (icon "image")
        Nothing -> span_ [class_ "card-media-placeholder"] (icon "photo_camera")
    div_ [class_ "card-body"] $ do
      -- The link covers the whole card (see .item-link in style.css).
      h3_ [class_ "item-description", title_ (T.pack (description item))] $
        a_ [class_ "item-link", href_ viewUrl] $
          toHtml $
            description item
      ul_ [class_ "card-meta"] $ do
        metaEntry "sell" "Category" (category item)
        metaEntry "location_on" "Location" (location item)
        metaEntry "inventory_2" "Container" (container item)
        -- Opens the PDF; above the card link, like the buttons.
        forM_ (invoice item) $ \name ->
          li_ [class_ "card-meta-entry card-invoice-entry"] $
            a_
              [ class_ "card-invoice"
              , href_ (T.pack ("/invoices/" ++ name))
              , target_ "_blank"
              , rel_ "noopener"
              , title_ "Invoice (PDF)"
              , makeAttribute "aria-label" "Invoice (PDF)"
              ]
              (icon "receipt_long")
    div_ [class_ "card-actions"] $ do
      when (quantity item > 1) $
        span_ [class_ "card-quantity", title_ "Quantity"] $
          toHtml ("×" ++ show (quantity item))
      a_ [class_ "icon-btn edit-btn", href_ editUrl, title_ "Edit item", makeAttribute "aria-label" "Edit item"] (icon "edit")
      button_
        [ type_ "button"
        , class_ "icon-btn delete-btn"
        , id_ (pack $ printf "delete-%d" (itemId item))
        , title_ "Delete item"
        , makeAttribute "aria-label" "Delete item"
        ]
        (icon "delete")
 where
  editUrl = pack $ printf "/edit/%d" (itemId item)
  viewUrl = pack $ printf "/item/%d" (itemId item)
  metaEntry :: T.Text -> T.Text -> Maybe String -> Html ()
  metaEntry iconName lbl val = forM_ val $ \v ->
    li_ [class_ "card-meta-entry", title_ (lbl <> ": " <> T.pack v)] $ do
      icon iconName
      span_ [class_ "card-meta-text"] (toHtml v)

{- | The page of one item: its photo on top (or a link to add one) and all
its properties below, with a button to edit it.
-}
renderItemView :: Item -> Html ()
renderItemView item = html_ $ do
  head_ $ do
    title_ (toHtml (description item))
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    link_ [rel_ "stylesheet", href_ "/style.css"]
    script_ [src_ "/script.js"] ("" :: T.Text)
  body_ $ do
    toHtmlRaw iconSprite
    div_ [class_ "form-container item-view"] $ do
      div_ [class_ "header-bar"] $ do
        a_ [href_ "/", class_ "back-btn"] $ do
          icon "arrow_back"
          "Back"
        a_ [href_ editUrl, class_ "primary-btn view-edit-btn"] $ do
          icon "edit"
          "Edit"
      h1_ [class_ "page-title view-title"] (toHtml (description item))
      case photo item of
        Just name ->
          div_ [class_ "view-photo"] $ do
            img_ [src_ (T.pack ("/photos/" ++ name)), alt_ (T.pack (description item)), class_ "item-image"]
            span_ [class_ "card-media-placeholder"] (icon "image")
        Nothing ->
          a_ [class_ "view-photo view-photo-empty", href_ (editUrl <> "#photo")] $ do
            icon "photo_camera"
            span_ "Add photo"
      dl_ [class_ "view-properties"] $ do
        listEntry "sell" "Category" (category item)
        listEntry "inventory_2" "Container" (container item)
        listEntry "location_on" "Location" (location item)
        property "Invoice" $ case invoice item of
          Just name ->
            a_ [class_ "view-tag view-invoice", href_ (T.pack ("/invoices/" ++ name)), target_ "_blank", rel_ "noopener"] $ do
              icon "receipt_long"
              "PDF"
          Nothing -> a_ [class_ "view-add-invoice", href_ (editUrl <> "#item-invoice")] "Add invoice"
        entry "Quantity" (Just (show (quantity item)))
        entry "Value" (money <$> value item)
        entry "Price" (money <$> price item)
        entry "Purchase date" (Just (showDay (date item)))
        entry "Expiry date" (showDay <$> expiry item)
        entry "ID" (Just (show (itemId item)))
 where
  editUrl = pack $ printf "/edit/%d" (itemId item)
  money :: Double -> String
  money = printf "%.2f"
  showDay = formatTime defaultTimeLocale "%Y-%m-%d"
  property :: T.Text -> Html () -> Html ()
  property lbl content = div_ [class_ "view-property"] $ dt_ (toHtml lbl) >> dd_ content
  unset = span_ [class_ "view-unset"] "–"
  entry lbl = property lbl . maybe unset toHtml
  -- Comma-separated values, one tag each.
  listEntry iconName lbl val = property lbl $ case filter (not . null) (map strip (splitCommas =<< maybe [] pure val)) of
    [] -> unset
    vals -> forM_ vals $ \v -> span_ [class_ "view-tag"] (icon iconName >> toHtml v)
  splitCommas = map T.unpack . T.splitOn "," . T.pack
  strip = T.unpack . T.strip . T.pack

{- | A Material Symbols icon from @vendor/icons/@ (via 'iconSprite', which
the page has to include); it takes the text colour. Decorative: buttons
with only an icon carry a label.
-}
icon :: T.Text -> Html ()
icon name =
  toHtmlRaw $
    "<svg class=\"icon\" aria-hidden=\"true\"><use href=\"#icon-" <> name <> "\"/></svg>"

{- | The add form (no item yet) or the edit form for an item.
| Crop editor shown by photo-editor.js once a photo has been picked.
-}
renderPhotoEditor :: Html ()
renderPhotoEditor = do
  p_ [class_ "photo-editor-message", hidden_ "hidden"] ""
  div_ [id_ "photo-editor", class_ "photo-editor", hidden_ "hidden"] $ do
    div_ [class_ "photo-editor-canvas"] $
      img_ [class_ "photo-editor-image", alt_ "Photo to crop"]
    div_ [class_ "photo-editor-toolbar"] $ do
      div_ [class_ "button-group", role_ "group", makeAttribute "aria-label" "Aspect ratio"] $ do
        tool [data_ "aspect" "NaN"] "Free"
        tool [data_ "aspect" "1"] "Square"
        tool [data_ "aspect" "1.3333333"] "4:3"
      div_ [class_ "button-group", role_ "group", makeAttribute "aria-label" "Rotate"] $ do
        tool [data_ "rotate" "-90", title_ "Rotate left", makeAttribute "aria-label" "Rotate left"] (icon "rotate_left")
        tool [data_ "rotate" "90", title_ "Rotate right", makeAttribute "aria-label" "Rotate right"] (icon "rotate_right")
      div_ [class_ "button-group"] $ do
        tool [data_ "action" "reset"] "Reset"
        tool [data_ "action" "cancel"] "Discard photo"
    p_ [class_ "photo-editor-hint"] "Drag the corners to crop, drag the photo to move it, pinch or scroll to zoom."
 where
  tool :: [Attribute] -> Html () -> Html ()
  tool attrs = button_ ([type_ "button", class_ "tool-btn"] ++ attrs)

isoDate :: Day -> T.Text
isoDate = T.pack . formatTime defaultTimeLocale "%Y-%m-%d"

renderItemForm :: Maybe Item -> Html ()
renderItemForm maybeItem = html_ $ do
  head_ $ do
    title_ (toHtml pageTitle)
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    link_ [rel_ "stylesheet", href_ "/vendor/cropper.min.css"]
    link_ [rel_ "stylesheet", href_ "/style.css"]
    script_ [src_ "/vendor/cropper.min.js"] ("" :: T.Text)
    script_ [src_ "/photo-editor.js"] ("" :: T.Text)
    script_ [src_ "/item-fields.js"] ("" :: T.Text)
  body_ $ do
    toHtmlRaw iconSprite
    div_ [class_ "form-container"] $ do
      div_ [class_ "header-bar"] $ do
        a_ [href_ "/", class_ "back-btn"] $ do
          icon "arrow_back"
          "Back"
        h1_ [class_ "page-title"] (toHtml pageTitle)
      form_ [action_ formAction, method_ "post", enctype_ "multipart/form-data", class_ "edit-form"] $ do
        textField "description" "Description" description [required_ "required", placeholder_ "Enter description"]
        numberField "value" "Value" (showMaybe . value) "0.01" [placeholder_ "0.00"]
        numberField "price" "Price" (showMaybe . price) "0.01" [placeholder_ "0.00"]
        numberField "quantity" "Quantity" (T.pack . show . quantity) "1" [placeholder_ "1"]
        -- Comma-separated values; item-fields.js makes them multi-select fields.
        textField "category" "Category" (fromMaybe "" . category) [placeholder_ "e.g. Electronics"]
        textField "container" "Container" (fromMaybe "" . container) [placeholder_ "e.g. Box A"]
        textField "location" "Location" (fromMaybe "" . location) [placeholder_ "e.g. Basement"]
        dateField "date" "Purchase date (default: today)" (Just . date)
        dateField "expiry" "Expiry date (e.g. for food or medicine)" expiry
        div_ [class_ "form-group"] $ do
          label_ [for_ "item-photo"] "Photo"
          forM_ (maybeItem >>= photo) $ \name -> do
            img_ [src_ (T.pack ("/photos/" ++ name)), alt_ "Current photo", class_ "form-photo"]
            label_ [class_ "checkbox-label"] $ do
              input_ [type_ "checkbox", name_ "remove-photo", value_ "1"]
              " Remove photo"
          -- Any image the browser can show; the editor turns it into a JPEG.
          input_ [type_ "file", name_ "photo", id_ "item-photo", accept_ "image/*"]
          renderPhotoEditor
        div_ [class_ "form-group"] $ do
          label_ [for_ "item-invoice"] "Invoice (PDF)"
          forM_ (maybeItem >>= invoice) $ \name -> do
            a_ [class_ "form-invoice", href_ (T.pack ("/invoices/" ++ name)), target_ "_blank", rel_ "noopener"] $ do
              icon "receipt_long"
              "Current invoice"
            label_ [class_ "checkbox-label"] $ do
              input_ [type_ "checkbox", name_ "remove-invoice", value_ "1"]
              " Remove invoice"
          input_ [type_ "file", name_ "invoice", id_ "item-invoice", accept_ "application/pdf,.pdf"]
        button_ [type_ "submit", class_ "submit-btn"] (if isNothing maybeItem then "Add Item" else "Update Item")
 where
  pageTitle :: T.Text
  pageTitle = if isNothing maybeItem then "Add New Item" else "Edit Item"
  formAction = maybe "/add" (("/edit/" <>) . T.pack . show . itemId) maybeItem
  current :: (Item -> T.Text) -> T.Text
  current f = maybe "" f maybeItem
  showMaybe = maybe "" (T.pack . show)
  field :: T.Text -> Html () -> [Attribute] -> Html ()
  field name lbl attrs =
    div_ [class_ "form-group"] $ do
      label_ [for_ ("item-" <> name)] lbl
      input_ ([name_ name, id_ ("item-" <> name), class_ "text-input"] ++ attrs)
  textField :: T.Text -> Html () -> (Item -> String) -> [Attribute] -> Html ()
  textField name lbl f attrs = field name lbl ([type_ "text", value_ (current (T.pack . f))] ++ attrs)
  dateField :: T.Text -> Html () -> (Item -> Maybe Day) -> Html ()
  dateField name lbl f = field name lbl [type_ "date", value_ (current (maybe "" isoDate . f))]
  numberField :: T.Text -> Html () -> (Item -> T.Text) -> T.Text -> [Attribute] -> Html ()
  numberField name lbl f step attrs = field name lbl ([type_ "number", step_ step, value_ (current f)] ++ attrs)

-- | Form fields shared by the add and edit forms.
data ItemForm = ItemForm
  { formDescription :: String
  , formValue :: Maybe Double
  , formPrice :: Maybe Double
  , formQuantity :: Int
  , formCategory :: Maybe String
  , formContainer :: Maybe String
  , formLocation :: Maybe String
  , formDate :: Either TL.Text (Maybe Day)
  -- ^ purchase date; blank keeps the current one (today for new items)
  , formExpiry :: Either TL.Text (Maybe Day)
  }

-- | Optional form parameter; missing or blank fields become 'Nothing'.
optParam :: T.Text -> ActionM (Maybe String)
optParam name = do
  rawValue <- lookup name <$> formFields
  return $ case fmap (T.unpack . T.strip) rawValue of
    Just "" -> Nothing
    other -> other

-- | The fields of the submitted form. Scotty 0.22 has its own function for them.
formFields :: ActionM [(T.Text, T.Text)]
#if MIN_VERSION_scotty(0,22,0)
formFields = formParams
#else
formFields = map (bimap TL.toStrict TL.toStrict) <$> params
#endif

readItemForm :: ActionM ItemForm
readItemForm =
  ItemForm
    <$> (fromMaybe "" <$> optParam "description")
    <*> ((>>= readMaybe) <$> optParam "value")
    <*> ((>>= readMaybe) <$> optParam "price")
    <*> (fromMaybe 1 . (>>= readMaybe) <$> optParam "quantity")
    <*> optParam "category"
    <*> optParam "container"
    <*> optParam "location"
    <*> dateParam "date" "Purchase date"
    <*> dateParam "expiry" "Expiry date"

-- | Optional date parameter in YYYY-MM-DD format, as sent by date inputs.
dateParam :: T.Text -> TL.Text -> ActionM (Either TL.Text (Maybe Day))
dateParam name label = do
  input <- optParam name
  return $ case input of
    Nothing -> Right Nothing
    Just str -> maybe (Left (label <> " must be a date like 2024-12-31")) (Right . Just) (parseDay str)

parseItemId :: ActionM (Maybe ItemId)
parseItemId = readMaybe <$> param "id"

{- | Files from the data directory that the web server may hand out: item
photos in @photos/@. Everything else, in particular the inventory database
itself, stays private.
-}
isPublicFile :: FilePath -> Bool
isPublicFile path =
  maybe False isPhotoFileName (stripPrefix "photos/" path)
    || maybe False isInvoiceFileName (stripPrefix "invoices/" path)

{- | Reject state-changing requests that a browser sends on behalf of another
site (CSRF). Current browsers say where a request comes from in
Sec-Fetch-Site; it has to be this server (@same-origin@) or the user
(@none@, e.g. a bookmark). Older browsers attach an Origin (or at least a
Referer) header; it has to name this server. Requests without any of these
headers (e.g. from curl or scripts) are not browser-initiated and pass
through.
-}
sameOriginOnly :: Middleware
sameOriginOnly app req respond
  | requestMethod req `elem` [methodGet, methodHead] = app req respond
  | Just site <- lookup "Sec-Fetch-Site" reqHeaders =
      if site `elem` ["same-origin", "none"] then app req respond else reject
  | maybe True isOwnOrigin origin = app req respond
  | otherwise = reject
 where
  reject = respond $ responseLBS forbidden403 [] "Cross-origin request rejected"
  reqHeaders = requestHeaders req
  origin = lookup "Origin" reqHeaders <|> lookup hReferer reqHeaders
  isOwnOrigin o = Just (authorityOf o) == lookup "Host" reqHeaders
  -- "http://host:port/path" -> "host:port"
  authorityOf = DBS.takeWhile (/= '/') . DBS.drop 3 . snd . DBS.breakSubstring "://"

{- | Headers that tell browsers to lock the page down: scripts, styles and
connections only from this server (no inline scripts), no embedding in
other sites' frames, no MIME sniffing (so an uploaded photo is never run as
a page), and no Referer to other sites. Images may also be @blob:@ and
@data:@ URLs, for the photo editor.
-}
securityHeaders :: Middleware
securityHeaders =
  addHeaders
    [ ("Content-Security-Policy", csp)
    , ("X-Content-Type-Options", "nosniff")
    , ("X-Frame-Options", "DENY")
    , ("Referrer-Policy", "same-origin")
    , ("Cross-Origin-Opener-Policy", "same-origin")
    , ("Cross-Origin-Resource-Policy", "same-origin")
    , ("Permissions-Policy", "geolocation=(), microphone=(), payment=(), usb=()")
    ]
 where
  csp =
    "default-src 'self'; script-src 'self'; style-src 'self'; img-src 'self' blob: data:; "
      <> "connect-src 'self' blob:; object-src 'none'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'"

{- | Largest request body accepted (10 MB). Requests are read into memory,
so without a limit one huge upload could exhaust it. Photos from the
photo editor are JPEGs of at most 1600 pixels, far below this.
-}
maxRequestBytes :: Word64
maxRequestBytes = 10 * 1024 * 1024

limitRequestSize :: Middleware
limitRequestSize app req respond = case requestBodyLength req of
  -- Browsers state the length, so this needs no reading at all.
  KnownLength len
    | len > maxRequestBytes -> respond $ responseLBS requestEntityTooLarge413 [] "Request too large"
  _ -> limitWhileReading app req respond
 where
  limitWhileReading =
    requestSizeLimitMiddleware $
      setMaxLengthForRequest (\_ -> return (Just maxRequestBytes)) defaultRequestSizeLimitSettings

{- | Require HTTP Basic authentication with the given password (any user
name is accepted, so household members can use their own name).
-}
requirePassword :: DBS.ByteString -> Middleware
requirePassword password =
  basicAuth (\_user given -> return (constantTimeEq given password)) "inven"

{- | Compare without short-circuiting, so response timing does not reveal how
much of a guessed password was right.
-}
constantTimeEq :: DBS.ByteString -> DBS.ByteString -> Bool
constantTimeEq a b =
  DBS.length a == DBS.length b
    && foldl' (.|.) 0 (DBS.zipWith (\x y -> ord x `xor` ord y) a b) == 0

{- | 'Dev' (@inven serve --dev@) is for working on inven itself: styles and
scripts are read from the current directory on every request, and browsers
are told not to cache anything, so a reload always shows the latest files.
-}
data ServeMode = Normal | Dev
  deriving (Eq, Show)

serveInventory :: String -> Int -> Maybe String -> ServeMode -> Store -> IO ()
serveInventory host port password mode store = do
  putStrLn $ "Serving inventory on http://" ++ host ++ ":" ++ show port
  when (mode == Dev) $ do
    inSource <- doesFileExist "style.css"
    if inSource
      then putStrLn "Development mode: styles and scripts are read from this directory on every request."
      else hPutStrLn stderr "Warning: --dev, but there is no style.css here; start inven in its source directory. Using the built-in files."
  let public = host `notElem` ["127.0.0.1", "localhost", "::1"]
  when (public && isNothing password) $
    hPutStrLn stderr "Warning: listening on a non-local address without a password. Set INVEN_PASSWORD_FILE or INVEN_PASSWORD to require one."
  when (public && maybe False ((< 16) . length) password) $
    hPutStrLn stderr "Warning: the password is shorter than 16 characters. Use a long random one, e.g. from `openssl rand -base64 24`."
  app <- inventoryApp password mode store
  runSettings (setHost (fromString host) $ setPort port defaultSettings) app

{- | The web app as a WAI application: security headers (on every response,
also the password prompt), password check (if a password is set), request
size limit, CSRF protection, photos, and the routes.
-}
inventoryApp :: Maybe String -> ServeMode -> Store -> IO Application
inventoryApp password mode store = do
  app <- scottyApp (routes mode store)
  return $
    (if mode == Dev then addHeaders [("Cache-Control", "no-store")] else id) $
      securityHeaders $
        maybe id (requirePassword . DBS.pack) password $
          limitRequestSize $
            sameOriginOnly app

-- | Run an action on the item with the ID from the URL, or answer 400/404.
withItem :: Store -> (Item -> ActionM ()) -> ActionM ()
withItem store action = do
  maybeItemId <- parseItemId
  case maybeItemId of
    Nothing -> status badRequest400 >> html "Invalid item ID"
    Just i -> do
      found <- liftIO $ getItem store i
      maybe (status notFound404 >> html "Item not found") action found

{- | The photo uploaded with a form, if any, as file extension and contents,
or an error message for an unsupported file. The type comes from the file's
contents, not from its name or the type the browser claims, so whatever is
stored is really an image of that type.
-}
uploadedPhoto :: ActionM (Maybe (Either TL.Text (String, DBS.ByteString)))
uploadedPhoto = do
  uploads <- files
  return $ case [info | ("photo", info) <- uploads, not (DBL.null (fileContent info))] of
    [] -> Nothing
    info : _ ->
      let contents = DBL.toStrict (fileContent info)
       in Just $ case photoType contents of
            Just ext -> Right (ext, contents)
            Nothing -> Left "Unsupported photo type; please use JPEG, PNG, WebP, or GIF"

-- | The file extension for the image format of the given file contents.

{- | The invoice uploaded with a form, if any, or an error message if it is
not a PDF (checked by its contents).
-}
uploadedInvoice :: ActionM (Maybe (Either TL.Text DBS.ByteString))
uploadedInvoice = do
  uploads <- files
  return $ case [info | ("invoice", info) <- uploads, not (DBL.null (fileContent info))] of
    [] -> Nothing
    info : _ ->
      let contents = DBL.toStrict (fileContent info)
       in Just $
            if "%PDF-" `DBS.isPrefixOf` contents
              then Right contents
              else Left "The invoice has to be a PDF file"

photoType :: DBS.ByteString -> Maybe String
photoType contents
  | "\xFF\xD8\xFF" `DBS.isPrefixOf` contents = Just ".jpg"
  | "\x89PNG\r\n\x1A\n" `DBS.isPrefixOf` contents = Just ".png"
  | "GIF87a" `DBS.isPrefixOf` contents || "GIF89a" `DBS.isPrefixOf` contents = Just ".gif"
  | "RIFF" `DBS.isPrefixOf` contents && "WEBP" `DBS.isPrefixOf` DBS.drop 8 contents = Just ".webp"
  | otherwise = Nothing

-- | Copy the fields of a submitted form into an item.
applyForm :: ItemForm -> Item -> Item
applyForm form it =
  it
    { description = formDescription form
    , value = formValue form
    , price = formPrice form
    , quantity = formQuantity form
    , category = formCategory form
    , container = formContainer form
    , location = formLocation form
    , date = fromMaybe (date it) (fromRight Nothing (formDate form))
    , expiry = fromRight (expiry it) (formExpiry form)
    }

routes :: ServeMode -> Store -> ScottyM ()
routes mode store = do
  middleware $ staticPolicy (predicate isPublicFile >-> addBase (storeDir store))
  get (regex "^/(style\\.css|script\\.js|sort\\.js|photo-editor\\.js|item-fields\\.js|vendor/[a-z0-9.-]+)$") $ do
    path <- param "1"
    found <- liftIO $ if mode == Dev then devAsset path else return (webAsset path)
    case found of
      Nothing -> next
      Just (contentType, contents) -> do
        setHeader "Content-Type" (TL.fromStrict contentType)
        raw (DBL.fromStrict contents)
  get "/" $ do
    inventory <- liftIO $ listItems store
    html $ renderText (renderInventory inventory)
  get "/add" $
    html $
      renderText (renderItemForm Nothing)
  post "/add" $ do
    form <- readItemForm
    upload <- uploadedPhoto
    invoiceUpload <- uploadedInvoice
    case validate form upload invoiceUpload of
      Just err -> status badRequest400 >> html err
      Nothing -> do
        today <- liftIO getCurrentDay
        let blank = Item 0 "" Nothing Nothing today 1 Nothing Nothing Nothing Nothing Nothing Nothing
        newId <- liftIO $ insertItem store (applyForm form blank)
        liftIO $ do
          savePhoto newId upload
          saveInvoice newId invoiceUpload
        redirect "/"
  get "/inventory" $ do
    inventory <- liftIO $ listItems store
    json inventory
  -- Rename a category, container or location in all items.
  post "/rename" $ do
    fieldName <- optParam "field"
    from <- optParam "from"
    to <- optParam "to"
    let listField = fieldName >>= (`lookup` [("category", CategoryField), ("container", ContainerField), ("location", LocationField)])
    case (,,) <$> listField <*> from <*> to of
      Just (f, old, new) | ',' `notElem` old ++ new -> do
        n <- liftIO $ renameValue store f (T.pack old) (T.pack new)
        json $ object ["renamed" .= n]
      _ -> do
        status badRequest400
        json $ object ["error" .= ("Needs a field, an old and a new name, without commas" :: String)]
  delete "/inventory/:id" $ do
    maybeItemId <- parseItemId
    case maybeItemId of
      Nothing -> do
        status badRequest400
        json $ object ["error" .= ("Invalid ID format" :: String)]
      Just delItemId -> do
        deleted <- liftIO $ deleteItem store delItemId
        if deleted
          then json $ object ["deleted" .= delItemId]
          else do
            status notFound404
            json $ object ["error" .= ("Item not found" :: String)]
  get "/item/:id" $
    withItem store $
      html . renderText . renderItemView
  get "/edit/:id" $
    withItem store $
      html . renderText . renderItemForm . Just
  post "/edit/:id" $
    withItem store $ \item -> do
      form <- readItemForm
      upload <- uploadedPhoto
      invoiceUpload <- uploadedInvoice
      removePhotoRequested <- isJust <$> optParam "remove-photo"
      removeInvoiceRequested <- isJust <$> optParam "remove-invoice"
      case validate form upload invoiceUpload of
        Just err -> status badRequest400 >> html err
        Nothing -> do
          liftIO $ do
            _ <- updateItem store (applyForm form item)
            when (removePhotoRequested && isNothing upload) $ removeItemPhoto store (itemId item)
            when (removeInvoiceRequested && isNothing invoiceUpload) $ removeItemInvoice store (itemId item)
            savePhoto (itemId item) upload
            saveInvoice (itemId item) invoiceUpload
          redirect "/"
 where
  validate form upload invoiceUpload
    | null (formDescription form) = Just "Description is required"
    | Left err <- formDate form = Just err
    | Left err <- formExpiry form = Just err
    | Just (Left err) <- upload = Just err
    | Just (Left err) <- invoiceUpload = Just err
    | otherwise = Nothing
  savePhoto i upload = forM_ upload $ \case
    Right (ext, contents) -> void (storePhoto store i ext contents)
    Left _ -> return ()
  saveInvoice i invoiceUpload = forM_ invoiceUpload $ \case
    Right contents -> void (storeInvoice store i contents)
    Left _ -> return ()
