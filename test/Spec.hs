{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Assets (devAsset, webAsset)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, replicateM_, (>=>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Time (Day, fromGregorian)
import Item
import Network.HTTP.Types (Header, hAuthorization, hContentType, methodDelete, methodPost)
import Network.Socket (AddrInfo (..), SocketType (Stream), close, connect, defaultProtocol, getAddrInfo, socket)
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SResponse (simpleBody))
import Store
import System.Directory (doesFileExist, listDirectory, withCurrentDirectory)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.Hspec.Wai
import Web

day :: Day
day = fromGregorian 2024 5 1

item :: Int -> String -> Item
item i desc =
  Item
    { itemId = i
    , description = desc
    , value = Nothing
    , price = Nothing
    , date = day
    , quantity = 1
    , category = Nothing
    , container = Nothing
    , location = Nothing
    , expiry = Nothing
    , photo = Nothing
    , invoice = Nothing
    }

{- | Run each test against the web app on a fresh, temporary data directory
holding the given items.
-}
withApp :: Maybe String -> [Item] -> SpecWith ((), Application) -> Spec
withApp = withAppIn Normal

withAppIn :: ServeMode -> Maybe String -> [Item] -> SpecWith ((), Application) -> Spec
withAppIn mode password items = around_ inTempDataDir . with app
 where
  app = do
    st <- getDataDir >>= openStore
    replaceItems st items
    inventoryApp password mode st

inTempDataDir :: IO () -> IO ()
inTempDataDir action = withSystemTempDirectory "inven-test" $ \dir -> do
  setEnv "INVEN_DATA_DIR" dir
  action

withTempStore :: (Store -> IO ()) -> IO ()
withTempStore action = withSystemTempDirectory "inven-test" (openStore >=> action)

postForm :: ByteString -> [Header] -> BL.ByteString -> WaiSession st SResponse
postForm path headers =
  request methodPost path ((hContentType, "application/x-www-form-urlencoded") : headers)

-- | A multipart form with text fields and one file field named "photo".
postMultipart :: ByteString -> [(BL.ByteString, BL.ByteString)] -> (BL.ByteString, BL.ByteString, BL.ByteString) -> WaiSession st SResponse
postMultipart path fields = postMultipartFile path fields "photo"

-- | A multipart form with text fields and one file field.
postMultipartFile :: ByteString -> [(BL.ByteString, BL.ByteString)] -> BL.ByteString -> (BL.ByteString, BL.ByteString, BL.ByteString) -> WaiSession st SResponse
postMultipartFile path fields fileField (fileName, contentType, contents) =
  request methodPost path [(hContentType, "multipart/form-data; boundary=" <> boundary)] body
 where
  boundary = "inventestboundary"
  part headers content = "--" <> BL.fromStrict boundary <> "\r\n" <> headers <> "\r\n\r\n" <> content <> "\r\n"
  body =
    mconcat [part ("Content-Disposition: form-data; name=\"" <> k <> "\"") v | (k, v) <- fields]
      <> part
        ( "Content-Disposition: form-data; name=\""
            <> fileField
            <> "\"; filename=\""
            <> fileName
            <> "\"\r\nContent-Type: "
            <> contentType
        )
        contents
      <> "--"
      <> BL.fromStrict boundary
      <> "--\r\n"

-- | The first bytes of real image files, as the server checks them.
jpegBytes, pngBytes, webpBytes :: ByteString
jpegBytes = "\xFF\xD8\xFF\xE0jpegdata"
pngBytes = "\x89PNG\r\n\x1A\npngdata"
webpBytes = "RIFF\0\0\0\0WEBPVP8 webpdata"

pdfBytes :: BL.ByteString
pdfBytes = "%PDF-1.4\n% test invoice\n%%EOF\n"

-- | The Content-Security-Policy the app sends.
csp :: ByteString
csp =
  "default-src 'self'; script-src 'self'; style-src 'self'; img-src 'self' blob: data:; "
    <> "connect-src 'self' blob:; object-src 'none'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'"

containsText :: ByteString -> BL.ByteString -> Bool
containsText needle haystack = needle `BS.isInfixOf` BL.toStrict haystack

main :: IO ()
main = hspec $ do
  describe "totalValue" $
    it "prefers value over price and multiplies by quantity" $ do
      let inv =
            [ (item 0 "a"){value = Just 10, price = Just 99, quantity = 2}
            , (item 1 "b"){price = Just 5}
            , item 2 "c"
            ]
      totalValue inv `shouldBe` 25

  describe "findItemsByRegex" $
    it "matches description and category case-insensitively" $ do
      let inv = [item 0 "Yamaha Piano", (item 1 "Score"){category = Just "Music"}, item 2 "Drill"]
      map itemId (findItemsByRegex "piano|music" inv) `shouldBe` [0, 1]

  describe "findExpiredItems" $
    it "lists items expiring today or earlier" $ do
      let inv =
            [ (item 0 "old"){expiry = Just (fromGregorian 2024 4 30)}
            , (item 1 "today"){expiry = Just day}
            , (item 2 "fresh"){expiry = Just (fromGregorian 2024 5 2)}
            , item 3 "never"
            ]
      map itemId (findExpiredItems day inv) `shouldBe` [0, 1]

  describe "parseDay" $ do
    it "parses ISO dates" $ parseDay "2024-05-01" `shouldBe` Just day
    it "rejects other input" $ parseDay "1.5.2024" `shouldBe` Nothing

  describe "isPublicFile" $ do
    it "allows photos and invoices" $
      map isPublicFile ["photos/3.jpg", "photos/12-1700000000.PNG", "photos/7.webp", "invoices/4-1700000000.pdf"]
        `shouldBe` [True, True, True, True]
    it "hides everything else" $
      map
        isPublicFile
        ["inven.db", "inventory.yml", "3.jpg", "photos/.jpg", "photos/a.jpg", "photos/../inven.db", "photos/-1.jpg", "photos/3.pdf", "invoices/3.jpg", "invoices/../inven.db"]
        `shouldBe` replicate 10 False

  describe "YAML" $
    it "round-trips all fields" $ do
      let full =
            (item 4 "Everything")
              { value = Just 1.5
              , price = Just 2
              , quantity = 3
              , category = Just "cat"
              , container = Just "box"
              , location = Just "attic"
              , expiry = Just day
              , photo = Just "4-1.jpg"
              , invoice = Just "4-2.pdf"
              }
      decodeItemsYaml (encodeItemsYaml [full, item 5 "Minimal"]) `shouldBe` Right [full, item 5 "Minimal"]

  around withTempStore $ describe "Store" $ do
    it "stores and loads all fields" $ \st -> do
      let full =
            (item 0 "Everything")
              { value = Just 1.5
              , price = Just 2
              , quantity = 3
              , category = Just "c"
              , container = Just "box"
              , location = Just "attic"
              , expiry = Just day
              }
      i <- insertItem st full
      getItem st i `shouldReturn` Just full{itemId = i}
    it "never reuses the ID of a deleted item" $ \st -> do
      a <- insertItem st (item 0 "a")
      b <- insertItem st (item 0 "b")
      deleteItem st b `shouldReturn` True
      c <- insertItem st (item 0 "c")
      (b > a, c > b) `shouldBe` (True, True)
    it "reports deleting a missing item" $ \st ->
      deleteItem st 42 `shouldReturn` False
    it "consumes down to zero, then prunes" $ \st -> do
      i <- insertItem st (item 0 "a"){quantity = 1}
      j <- insertItem st (item 0 "b"){quantity = 2}
      consumeItem st i `shouldReturn` Just 0
      consumeItem st i `shouldReturn` Just 0
      consumeItem st 99 `shouldReturn` Nothing
      pruneItems st `shouldReturn` 1
      map itemId <$> listItems st `shouldReturn` [j]
    it "updates items" $ \st -> do
      i <- insertItem st (item 0 "a")
      updateItem st (item i "renamed") `shouldReturn` True
      fmap description <$> getItem st i `shouldReturn` Just "renamed"
    it "renames a value in all items, ignoring case and merging duplicates" $ \st -> do
      forM_ [Just "bike", Just "tool,Bike", Just "bike, bicycle", Just "motorbike", Nothing] $ \c ->
        insertItem st (item 0 "x"){category = c, location = Just "bike"}
      renameValue st CategoryField "bike" "Bicycle" `shouldReturn` 3
      map category <$> listItems st
        `shouldReturn` [Just "Bicycle", Just "tool, Bicycle", Just "Bicycle", Just "motorbike", Nothing]
      map location <$> listItems st `shouldReturn` replicate 5 (Just "bike")
      renameValue st CategoryField "car" "auto" `shouldReturn` 0
    it "replaces the whole inventory keeping IDs" $ \st -> do
      _ <- insertItem st (item 0 "old")
      replaceItems st [item 7 "x", item 3 "y"]
      map itemId <$> listItems st `shouldReturn` [3, 7]
    it "stores photos and deletes them with their item" $ \st -> do
      i <- insertItem st (item 0 "a")
      storePhoto st i ".JPG" "data" `shouldReturn` True
      Just name <- (>>= photo) <$> getItem st i
      BS.readFile (photosDir st </> name) `shouldReturn` "data"
      _ <- deleteItem st i
      doesFileExist (photosDir st </> name) `shouldReturn` False
    it "stores invoices and deletes them when replaced, pruned or edited away" $ \st -> do
      i <- insertItem st (item 0 "a")
      storeInvoice st i "%PDF-1" `shouldReturn` True
      Just first <- (>>= invoice) <$> getItem st i
      BS.readFile (invoicesDir st </> first) `shouldReturn` "%PDF-1"
      Just it' <- getItem st i
      _ <- updateItem st it'{quantity = 0}
      pruneItems st `shouldReturn` 1
      doesFileExist (invoicesDir st </> first) `shouldReturn` False
      j <- insertItem st (item 0 "b")
      _ <- storeInvoice st j "%PDF-2"
      Just second <- (>>= invoice) <$> getItem st j
      replaceItems st []
      doesFileExist (invoicesDir st </> second) `shouldReturn` False
    it "rejects unsupported photo types" $ \st -> do
      i <- insertItem st (item 0 "a")
      storePhoto st i ".exe" "x" `shouldThrow` anyIOException

  describe "import from inven 1.0" $
    it "imports inventory.yml and photos, keeping IDs" $
      withSystemTempDirectory "inven-test" $ \dir -> do
        BS.writeFile (dir </> "inventory.yml") (encodeItemsYaml [item 3 "Piano", item 8 "Drill"])
        BS.writeFile (dir </> "8.png") "png"
        st <- openStore dir
        items <- listItems st
        map itemId items `shouldBe` [3, 8]
        map photo items `shouldBe` [Nothing, Just "8.png"]
        BS.readFile (photosDir st </> "8.png") `shouldReturn` "png"
        doesFileExist (dir </> "inventory.yml") `shouldReturn` False
        doesFileExist (dir </> "inventory.yml.imported") `shouldReturn` True
        -- Opening it again does not import twice.
        st' <- openStore dir
        length <$> listItems st' `shouldReturn` 2

  describe "photoType" $ do
    it "recognises JPEG, PNG, GIF and WebP by their contents" $
      map photoType [jpegBytes, pngBytes, "GIF89a...", webpBytes] `shouldBe` map Just [".jpg", ".png", ".gif", ".webp"]
    it "rejects anything else" $
      map photoType ["", "<svg xmlns=\"http://www.w3.org/2000/svg\"/>", "RIFF\0\0\0\0WAVE", "MZ"] `shouldBe` replicate 4 Nothing

  describe "request size limit" $
    it "makes the server answer 413 to bodies over the limit" $
      withTempStore $ \st -> do
        app <- inventoryApp Nothing Normal st
        testWithApplication (return app) $ \port -> do
          let bodyLen = maxRequestBytes + 1
              headers =
                "POST /add HTTP/1.1\r\nHost: localhost\r\nContent-Type: application/x-www-form-urlencoded\r\n"
                  <> "Content-Length: "
                  <> BS8.pack (show bodyLen)
                  <> "\r\n\r\n"
              chunk = BS.replicate 65536 120
          addr : _ <- getAddrInfo Nothing (Just "127.0.0.1") (Just (show port))
          bracket (socket (addrFamily addr) Stream defaultProtocol) close $ \sock -> do
            connect sock (addrAddress addr)
            sendAll sock headers
            -- The server may answer and close before the whole body is sent.
            _ <- try (replicateM_ (fromIntegral (bodyLen `div` 65536) + 1) (sendAll sock chunk)) :: IO (Either IOException ())
            reply <- recv sock 4096
            BS.take 12 reply `shouldBe` "HTTP/1.1 413"

  describe "web app" $ withApp Nothing [item 0 "Hammer"] $ do
    it "shows the inventory" $
      get "/" `shouldRespondWith` 200
    it "serves embedded assets" $
      get "/style.css" `shouldRespondWith` 200{matchHeaders = ["Content-Type" <:> "text/css; charset=utf-8"]}
    it "serves the photo editor and its library" $ do
      get "/photo-editor.js" `shouldRespondWith` 200
      get "/vendor/cropper.min.js" `shouldRespondWith` 200
      get "/vendor/cropper.min.css" `shouldRespondWith` 200{matchHeaders = ["Content-Type" <:> "text/css; charset=utf-8"]}
      get "/vendor/missing.js" `shouldRespondWith` 404
    it "renders the collapsed overview and serves parallel-plots with d3" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "<details class=\"overview-panel\" id=\"overview-panel\">"
      get "/vendor/d3.min.js" `shouldRespondWith` 200
      get "/vendor/parallel-plots.js" `shouldRespondWith` 200
      get "/vendor/parallel-plots.css" `shouldRespondWith` 200{matchHeaders = ["Content-Type" <:> "text/css; charset=utf-8"]}
    it "replaces the chart filters with a status line" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "id=\"filter-count\""
      liftIO $ simpleBody resp `shouldNotSatisfy` containsText "crossfilter"
      get "/vendor/crossfilter.min.js" `shouldRespondWith` 404
    it "renders the sort control and serves sort.js" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "data-sort=\"category\""
      get "/sort.js" `shouldRespondWith` 200
    it "puts the text fields on the item cards for sorting" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "data-description=\"Hammer\""
    it "links each item card to its item page" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "href=\"/item/0\""
    it "shows an item with all its properties" $ do
      postForm "/edit/0" [] "description=Hammer&category=tool%2C+toy&location=garage&value=12.5" `shouldRespondWith` 302
      resp <- get "/item/0"
      get "/item/0" `shouldRespondWith` 200
      forM_ ["Hammer", "Category", "tool", "toy", "garage", "12.50", "Expiry date", "href=\"/edit/0\"", "href=\"/edit/0#photo\""] $ \t ->
        liftIO $ simpleBody resp `shouldSatisfy` containsText t
      get "/item/99" `shouldRespondWith` 404
      get "/item/x" `shouldRespondWith` 400
    it "shows the crop editor on the edit form" $ do
      resp <- get "/edit/0"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "id=\"photo-editor\""
    it "does not expose the database" $ do
      get "/inven.db" `shouldRespondWith` 404
      get "/photos/../inven.db" `shouldRespondWith` 404
    it "adds items" $ do
      postForm "/add" [] "description=Saw&quantity=2" `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "Saw"
    it "rejects cross-site form posts" $
      postForm "/add" [("Origin", "https://evil.example")] "description=Evil" `shouldRespondWith` 403
    it "accepts same-origin form posts" $
      postForm "/add" [("Origin", "http://localhost"), ("Host", "localhost")] "description=Nail" `shouldRespondWith` 302
    it "rejects posts that the browser marks as cross-site" $ do
      postForm "/add" [("Sec-Fetch-Site", "cross-site")] "description=Evil" `shouldRespondWith` 403
      postForm "/add" [("Sec-Fetch-Site", "same-site")] "description=Evil" `shouldRespondWith` 403
      -- Sec-Fetch-Site wins over a matching Origin, which an attacker's subdomain could not fake anyway.
      postForm "/add" [("Sec-Fetch-Site", "cross-site"), ("Origin", "http://localhost"), ("Host", "localhost")] "description=Evil"
        `shouldRespondWith` 403
    it "accepts posts that the browser marks as same-origin" $
      postForm "/add" [("Sec-Fetch-Site", "same-origin")] "description=Nail" `shouldRespondWith` 302
    it "sends security headers" $
      get "/"
        `shouldRespondWith` 200
          { matchHeaders =
              [ "Content-Security-Policy" <:> csp
              , "X-Content-Type-Options" <:> "nosniff"
              , "X-Frame-Options" <:> "DENY"
              , "Referrer-Policy" <:> "same-origin"
              ]
          }
    it "puts only the SVG icons into the icon sprite" $ do
      resp <- get "/"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "id=\"icon-search\""
      liftIO $ simpleBody resp `shouldNotSatisfy` containsText "id=\"icon-LICENSE\""
    it "has no inline event handlers, which the CSP would block" $ do
      forM_ ["/", "/add", "/edit/0", "/item/0"] $ \path -> do
        resp <- get path
        liftIO $ forM_ ["onclick=", "oninput=", "onerror=", "onload=", "onchange=", "onsubmit="] $ \attr ->
          simpleBody resp `shouldNotSatisfy` containsText attr
      liftIO $ csp `shouldNotSatisfy` BS.isInfixOf "unsafe"
    it "sets purchase and expiry dates" $ do
      postForm "/edit/0" [] "description=Hammer&date=2020-02-03&expiry=2030-01-01" `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"date\":\"2020-02-03\""
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"expiry\":\"2030-01-01\""
    it "keeps the purchase date and clears the expiry when left blank" $ do
      postForm "/edit/0" [] "description=Hammer&expiry=2030-01-01" `shouldRespondWith` 302
      postForm "/edit/0" [] "description=Hammer&date=&expiry=" `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"date\":\"2024-05-01\""
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"expiry\":null"
    it "serves the multi-select fields for the item form" $ do
      resp <- get "/edit/0"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "src=\"/item-fields.js\""
      get "/item-fields.js" `shouldRespondWith` 200
    it "stores several categories, containers and locations" $ do
      postForm "/edit/0" [] "description=Hammer&category=tool%2C+toy&container=box%2C+shelf&location=garage%2C+attic" `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ forM_ ["\"category\":\"tool, toy\"", "\"container\":\"box, shelf\"", "\"location\":\"garage, attic\""] $ \field ->
        simpleBody resp `shouldSatisfy` containsText field
    it "renames a value everywhere" $ do
      postForm "/edit/0" [] "description=Hammer&location=garage" `shouldRespondWith` 302
      postForm "/rename" [] "field=location&from=garage&to=shed" `shouldRespondWith` "{\"renamed\":1}"
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"location\":\"shed\""
    it "rejects invalid and cross-site renames" $ do
      forM_ ["field=description&from=Hammer&to=Saw", "field=category&from=a&to=", "field=category&from=a&to=b%2Cc"] $ \body ->
        postForm "/rename" [] body `shouldRespondWith` 400
      postForm "/rename" [("Sec-Fetch-Site", "cross-site")] "field=category&from=a&to=b" `shouldRespondWith` 403
    it "rejects invalid dates" $
      postForm "/add" [] "description=Milk&expiry=tomorrow" `shouldRespondWith` 400
    it "rejects items without description" $
      postForm "/add" [] "description=" `shouldRespondWith` 400
    it "edits items" $ do
      postForm "/edit/0" [] "description=Sledgehammer&quantity=1" `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "Sledgehammer"
    it "deletes items" $ do
      request methodDelete "/inventory/0" [] "" `shouldRespondWith` 200
      get "/edit/0" `shouldRespondWith` 404
      request methodDelete "/inventory/0" [] "" `shouldRespondWith` 404

  describe "web app photos" $ withApp Nothing [item 0 "Chair"] $ do
    it "stores a photo uploaded with a new item and serves it" $ do
      postMultipart "/add" [("description", "Lamp")] ("lamp.JPG", "image/jpeg", BL.fromStrict jpegBytes) `shouldRespondWith` 302
      resp <- get "/"
      let body = BL.toStrict (simpleBody resp)
          src = BS.takeWhile (/= 34) (snd (BS.breakSubstring "/photos/" body)) -- up to the closing quote
      liftIO $ src `shouldSatisfy` BS.isSuffixOf ".jpg"
      photoResp <- get src
      liftIO $ BL.toStrict (simpleBody photoResp) `shouldBe` jpegBytes
      get src `shouldRespondWith` 200{matchHeaders = ["X-Content-Type-Options" <:> "nosniff"]}
    it "names the photo after its contents, not its name or claimed type" $ do
      postMultipart "/add" [("description", "Phone pic")] ("blob.jpg", "application/octet-stream", BL.fromStrict pngBytes) `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText ".png"
    it "rejects files that only claim to be images" $ do
      postMultipart "/add" [("description", "Fake")] ("fake.jpg", "image/jpeg", "<html><script>alert(1)</script>") `shouldRespondWith` 400
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldNotSatisfy` containsText "Fake"
    it "rejects unsupported files without adding the item" $ do
      postMultipart "/add" [("description", "Virus")] ("x.exe", "application/octet-stream", "MZ") `shouldRespondWith` 400
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldNotSatisfy` containsText "Virus"
    it "replaces and removes photos when editing" $ do
      postMultipart "/edit/0" [("description", "Chair")] ("a.png", "image/png", BL.fromStrict pngBytes) `shouldRespondWith` 302
      postMultipart "/edit/0" [("description", "Chair")] ("b.webp", "image/webp", BL.fromStrict webpBytes) `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText ".webp"
      postMultipart "/edit/0" [("description", "Chair"), ("remove-photo", "1")] ("", "application/octet-stream", "")
        `shouldRespondWith` 302
      resp' <- get "/inventory"
      liftIO $ simpleBody resp' `shouldSatisfy` containsText "\"photo\":null"

  describe "web app invoices" $ withApp Nothing [item 0 "Chair"] $ do
    it "stores a PDF invoice, serves it and links it from the card and item page" $ do
      postMultipartFile "/edit/0" [("description", "Chair")] "invoice" ("bill.pdf", "application/pdf", pdfBytes) `shouldRespondWith` 302
      resp <- get "/item/0"
      let body = BL.toStrict (simpleBody resp)
          src = BS.takeWhile (/= 34) (snd (BS.breakSubstring "/invoices/" body))
      liftIO $ src `shouldSatisfy` BS.isSuffixOf ".pdf"
      get src `shouldRespondWith` 200{matchHeaders = ["Content-Type" <:> "application/pdf"]}
      cards <- get "/"
      liftIO $ simpleBody cards `shouldSatisfy` containsText src
    it "rejects invoices that are not PDFs" $ do
      postMultipartFile "/edit/0" [("description", "Chair")] "invoice" ("bill.pdf", "application/pdf", BL.fromStrict jpegBytes) `shouldRespondWith` 400
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"invoice\":null"
    it "removes the invoice when editing and with the item" $ do
      postMultipartFile "/add" [("description", "Desk")] "invoice" ("d.pdf", "application/pdf", pdfBytes) `shouldRespondWith` 302
      postMultipartFile "/edit/0" [("description", "Chair")] "invoice" ("c.pdf", "application/pdf", pdfBytes) `shouldRespondWith` 302
      postMultipartFile "/edit/0" [("description", "Chair"), ("remove-invoice", "1")] "invoice" ("", "application/octet-stream", "") `shouldRespondWith` 302
      resp <- get "/inventory"
      liftIO $ simpleBody resp `shouldSatisfy` containsText "\"invoice\":null"
      request methodDelete "/inventory/1" [] "" `shouldRespondWith` 200
      dir <- liftIO getDataDir
      liftIO $ listDirectory (dir </> "invoices") `shouldReturn` []

  describe "web app in development mode" $ withAppIn Dev Nothing [item 0 "Chair"] $ do
    it "tells browsers not to cache anything" $ do
      get "/" `shouldRespondWith` 200{matchHeaders = ["Cache-Control" <:> "no-store"]}
      get "/style.css" `shouldRespondWith` 200{matchHeaders = ["Cache-Control" <:> "no-store"]}
    it "serves the styles from the source directory" $ do
      resp <- get "/style.css"
      onDisk <- liftIO $ BL.readFile "style.css"
      liftIO $ simpleBody resp `shouldBe` onDisk

  describe "devAsset" $ do
    it "reads assets from the current directory, falling back to the built-in ones" $
      withSystemTempDirectory "inven-dev" $ \dir -> withCurrentDirectory dir $ do
        fmap snd <$> devAsset "script.js" `shouldReturn` fmap snd (webAsset "script.js")
        BS.writeFile "script.js" "// changed"
        fmap snd <$> devAsset "script.js" `shouldReturn` Just "// changed"
    it "only reads the files of built-in assets" $
      withSystemTempDirectory "inven-dev" $ \dir -> withCurrentDirectory dir $ do
        BS.writeFile "inven.db" "secret"
        fmap snd <$> devAsset "inven.db" `shouldReturn` Nothing
        fmap snd <$> devAsset "../inven.db" `shouldReturn` Nothing

  describe "web app with password" $ withApp (Just "secret") [] $ do
    it "requires the password" $ do
      get "/" `shouldRespondWith` 401
      request "GET" "/" [(hAuthorization, "Basic bWU6d3Jvbmc=")] "" `shouldRespondWith` 401 -- me:wrong
    it "sends security headers with the password prompt" $
      get "/" `shouldRespondWith` 401{matchHeaders = ["X-Frame-Options" <:> "DENY"]}
    it "accepts the password with any user name" $
      request "GET" "/" [(hAuthorization, "Basic bWU6c2VjcmV0")] "" `shouldRespondWith` 200 -- me:secret
