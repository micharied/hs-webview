{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module WebView.Extras (enableReloadShortcuts, enableFindInPage) where

import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.String (withCString)
import qualified HsBindgen.Runtime.PtrConst as PtrConst

import WebView.Error (WebviewError, toResult)
import WebView.Internal (WebView)
import WebView.Internal.EmbedJS (embedJS)
import qualified WebView.Raw.Unsafe as Raw

-- | Install Cmd/Ctrl+R and F5 shortcuts for the current and future pages.
-- Call this before any navigation/setHtml to affect the first load.
enableReloadShortcuts :: WebView -> IO (Either WebviewError ())
enableReloadShortcuts wv =
  withCString (T.unpack reloadShortcutScript) $ \cstr ->
    toResult <$> Raw.webview_init wv (PtrConst.unsafeFromPtr cstr)

reloadShortcutScript :: Text
reloadShortcutScript = T.pack $(embedJS "js/reload-shortcuts.js")

-- | Install a Cmd/Ctrl+F find-in-page overlay for the current and future
-- pages, similar to a browser's find bar. Call this before any
-- navigation/setHtml to affect the first load.
enableFindInPage :: WebView -> IO (Either WebviewError ())
enableFindInPage wv =
  withCString (T.unpack findInPageScript) $ \cstr ->
    toResult <$> Raw.webview_init wv (PtrConst.unsafeFromPtr cstr)

findInPageScript :: Text
findInPageScript = T.pack $(embedJS "js/find-in-page.js")
