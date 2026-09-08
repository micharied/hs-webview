-- | Compile-time embedding of JS source files, so scripts injected via
-- @webview_init@ can live in real @.js@ files instead of Haskell string
-- literals.
module WebView.Internal.EmbedJS (embedJS) where

import Language.Haskell.TH (Exp, Q, runIO)
import Language.Haskell.TH.Syntax (lift, qAddDependentFile)

-- | Splice the contents of a JS file (given as a package-root-relative
-- path) in as a 'String' literal. Use as @$(embedJS "js/foo.js")@.
embedJS :: FilePath -> Q Exp
embedJS path = do
  qAddDependentFile path
  contents <- runIO (readFile path)
  lift contents
