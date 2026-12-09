{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module WebView.Raw.Safe
    ( WebView.Raw.Safe.webview_create
    , WebView.Raw.Safe.webview_destroy
    , WebView.Raw.Safe.webview_run
    , WebView.Raw.Safe.webview_terminate
    , WebView.Raw.Safe.webview_dispatch
    , WebView.Raw.Safe.webview_get_window
    , WebView.Raw.Safe.webview_get_native_handle
    , WebView.Raw.Safe.webview_set_title
    , WebView.Raw.Safe.webview_set_size
    , WebView.Raw.Safe.webview_navigate
    , WebView.Raw.Safe.webview_set_html
    , WebView.Raw.Safe.webview_init
    , WebView.Raw.Safe.webview_eval
    , WebView.Raw.Safe.webview_bind
    , WebView.Raw.Safe.webview_unbind
    , WebView.Raw.Safe.webview_return
    , WebView.Raw.Safe.webview_version
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)
import WebView.Raw

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <webview/webview.h>"
  , "webview_t hs_bindgen_57a100a2dbed06ad ("
  , "  signed int arg1,"
  , "  void *arg2"
  , ")"
  , "{"
  , "  return (webview_create)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_7cfa88c6415d344e ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_destroy)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_2f1487d6f0824c7e ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_run)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_ffab00ebb2450d5b ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_terminate)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_cb7a0f2cf1026896 ("
  , "  webview_t arg1,"
  , "  void (*arg2) ("
  , "  webview_t arg1,"
  , "  void *arg2"
  , "),"
  , "  void *arg3"
  , ")"
  , "{"
  , "  return (webview_dispatch)(arg1, arg2, arg3);"
  , "}"
  , "void *hs_bindgen_5aec7b10644a8fcc ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_get_window)(arg1);"
  , "}"
  , "void *hs_bindgen_b0ec7d0f11f68ed1 ("
  , "  webview_t arg1,"
  , "  webview_native_handle_kind_t arg2"
  , ")"
  , "{"
  , "  return (webview_get_native_handle)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_e8ff0c4c1185b01c ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_set_title)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_c76fbfab4f559881 ("
  , "  webview_t arg1,"
  , "  signed int arg2,"
  , "  signed int arg3,"
  , "  webview_hint_t arg4"
  , ")"
  , "{"
  , "  return (webview_set_size)(arg1, arg2, arg3, arg4);"
  , "}"
  , "webview_error_t hs_bindgen_884ae06ecda3c256 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_navigate)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_a13bf572da9e1384 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_set_html)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_521e873d09a4d7a5 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_init)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_69fc8b7b4d230359 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_eval)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_c2b14124ccaaea79 ("
  , "  webview_t arg1,"
  , "  char const *arg2,"
  , "  void (*arg3) ("
  , "  char const *arg1,"
  , "  char const *arg2,"
  , "  void *arg3"
  , "),"
  , "  void *arg4"
  , ")"
  , "{"
  , "  return (webview_bind)(arg1, arg2, arg3, arg4);"
  , "}"
  , "webview_error_t hs_bindgen_eecdb5b94cb92b3c ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_unbind)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_bd12679eb6e0f329 ("
  , "  webview_t arg1,"
  , "  char const *arg2,"
  , "  signed int arg3,"
  , "  char const *arg4"
  , ")"
  , "{"
  , "  return (webview_return)(arg1, arg2, arg3, arg4);"
  , "}"
  , "webview_version_info_t const *hs_bindgen_d9c157c58e92278e (void)"
  , "{"
  , "  return (webview_version)();"
  , "}"
  ]))

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_create@
foreign import ccall safe "hs_bindgen_57a100a2dbed06ad" hs_bindgen_57a100a2dbed06ad_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_create@
hs_bindgen_57a100a2dbed06ad ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO Webview_t
hs_bindgen_57a100a2dbed06ad =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_57a100a2dbed06ad_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Creates a new webview instance.

    [__@debug@__]: Enable developer tools if supported by the backend.

    [__@window@__]: Optional native window handle, i.e. @GtkWindow@ pointer @NSWindow@ pointer (Cocoa) or @HWND@ (Win32). If non-null, the webview widget is embedded into the given window, and the caller is expected to assume responsibility for the window as well as application lifecycle. If the window handle is null, a new window is created and both the window and application lifecycle are managed by the webview instance.

    __Remark:__ Win32: The function also accepts a pointer to @HWND@ (Win32) in the window parameter for backward compatibility.

    __Remark:__ Win32/WebView2: @CoInitializeEx@ should be called with @COINIT_APARTMENTTHREADED@ before attempting to call this function with an existing window. Omitting this step may cause WebView2 initialization to fail.

    __Returns:__ @NULL@ on failure. Creation can fail for various reasons such as when required runtime dependencies are missing or when window creation fails.

    [__@WEBVIEW_ERROR_MISSING_DEPENDENCY@__]: May be returned if WebView2 is unavailable on Windows.

    __C declaration:__ @webview_create@

    __defined at:__ @api.h 60:23@

    __exported by:__ @webview\/webview.h@
-}
webview_create ::
     BG.CInt
     {- ^

          [__@debug@__]: Enable developer tools if supported by the backend.

          __C declaration:__ @debug@
     -}
  -> BG.Ptr BG.Void
     {- ^

          [__@window@__]: Optional native window handle, i.e. @GtkWindow@ pointer @NSWindow@ pointer (Cocoa) or @HWND@ (Win32). If non-null, the webview widget is embedded into the given window, and the caller is expected to assume responsibility for the window as well as application lifecycle. If the window handle is null, a new window is created and both the window and application lifecycle are managed by the webview instance.

          __C declaration:__ @window@
     -}
  -> IO Webview_t
webview_create = hs_bindgen_57a100a2dbed06ad

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_destroy@
foreign import ccall safe "hs_bindgen_7cfa88c6415d344e" hs_bindgen_7cfa88c6415d344e_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_destroy@
hs_bindgen_7cfa88c6415d344e ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_7cfa88c6415d344e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_7cfa88c6415d344e_base (BG.toFFIType x0))

{-| Destroys a webview instance and closes the native window.

    [__@w@__]: The webview instance.

    __C declaration:__ @webview_destroy@

    __defined at:__ @api.h 67:29@

    __exported by:__ @webview\/webview.h@
-}
webview_destroy ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> IO Webview_error_t
webview_destroy = hs_bindgen_7cfa88c6415d344e

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_run@
foreign import ccall safe "hs_bindgen_2f1487d6f0824c7e" hs_bindgen_2f1487d6f0824c7e_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_run@
hs_bindgen_2f1487d6f0824c7e ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_2f1487d6f0824c7e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2f1487d6f0824c7e_base (BG.toFFIType x0))

{-| Runs the main loop until it's terminated.

    [__@w@__]: The webview instance.

    __C declaration:__ @webview_run@

    __defined at:__ @api.h 74:29@

    __exported by:__ @webview\/webview.h@
-}
webview_run ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> IO Webview_error_t
webview_run = hs_bindgen_2f1487d6f0824c7e

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_terminate@
foreign import ccall safe "hs_bindgen_ffab00ebb2450d5b" hs_bindgen_ffab00ebb2450d5b_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_terminate@
hs_bindgen_ffab00ebb2450d5b ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_ffab00ebb2450d5b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ffab00ebb2450d5b_base (BG.toFFIType x0))

{-| Stops the main loop. It is safe to call this function from another background thread.

    [__@w@__]: The webview instance.

    __C declaration:__ @webview_terminate@

    __defined at:__ @api.h 82:29@

    __exported by:__ @webview\/webview.h@
-}
webview_terminate ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> IO Webview_error_t
webview_terminate = hs_bindgen_ffab00ebb2450d5b

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_dispatch@
foreign import ccall safe "hs_bindgen_cb7a0f2cf1026896" hs_bindgen_cb7a0f2cf1026896_base ::
     BG.Ptr BG.Void
  -> BG.FunPtr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_dispatch@
hs_bindgen_cb7a0f2cf1026896 ::
     Webview_t
  -> BG.FunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void
  -> IO Webview_error_t
hs_bindgen_cb7a0f2cf1026896 =
  \x0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_cb7a0f2cf1026896_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2))

{-| Schedules a function to be invoked on the thread with the run/event loop.

    Since library functions generally do not have thread safety guarantees, this function can be used to schedule code to execute on the main/GUI thread and thereby make that execution safe in multi-threaded applications.

    [__@w@__]: The webview instance.

    [__@fn@__]: The function to be invoked.

    [__@arg@__]: An optional argument passed along to the callback function.

    __C declaration:__ @webview_dispatch@

    __defined at:__ @api.h 95:29@

    __exported by:__ @webview\/webview.h@
-}
webview_dispatch ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> BG.FunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())
     {- ^

          [__@fn@__]: The function to be invoked.

          __C declaration:__ @fn@
     -}
  -> BG.Ptr BG.Void
     {- ^

          [__@arg@__]: An optional argument passed along to the callback function.

          __C declaration:__ @arg@
     -}
  -> IO Webview_error_t
webview_dispatch = hs_bindgen_cb7a0f2cf1026896

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_get_window@
foreign import ccall safe "hs_bindgen_5aec7b10644a8fcc" hs_bindgen_5aec7b10644a8fcc_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_get_window@
hs_bindgen_5aec7b10644a8fcc ::
     Webview_t
  -> IO (BG.Ptr BG.Void)
hs_bindgen_5aec7b10644a8fcc =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_5aec7b10644a8fcc_base (BG.toFFIType x0))

{-| Returns the native handle of the window associated with the webview instance. The handle can be a @GtkWindow@ pointer (GTK), @NSWindow@ pointer (Cocoa) or @HWND@ (Win32).

    [__@w@__]: The webview instance.

    __Returns:__ The handle of the native window.

    __C declaration:__ @webview_get_window@

    __defined at:__ @api.h 107:19@

    __exported by:__ @webview\/webview.h@
-}
webview_get_window ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> IO (BG.Ptr BG.Void)
webview_get_window = hs_bindgen_5aec7b10644a8fcc

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_get_native_handle@
foreign import ccall safe "hs_bindgen_b0ec7d0f11f68ed1" hs_bindgen_b0ec7d0f11f68ed1_base ::
     BG.Ptr BG.Void
  -> BG.CUInt
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_get_native_handle@
hs_bindgen_b0ec7d0f11f68ed1 ::
     Webview_t
  -> Webview_native_handle_kind_t
  -> IO (BG.Ptr BG.Void)
hs_bindgen_b0ec7d0f11f68ed1 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_b0ec7d0f11f68ed1_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Get a native handle of choice.

    [__@w@__]: The webview instance.

    [__@kind@__]: The kind of handle to retrieve.

    __Returns:__ The native handle or @NULL@ .

    @since 0.11

    __C declaration:__ @webview_get_native_handle@

    __defined at:__ @api.h 117:19@

    __exported by:__ @webview\/webview.h@
-}
webview_get_native_handle ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> Webview_native_handle_kind_t
     {- ^

          [__@kind@__]: The kind of handle to retrieve.

          __C declaration:__ @kind@
     -}
  -> IO (BG.Ptr BG.Void)
webview_get_native_handle =
  hs_bindgen_b0ec7d0f11f68ed1

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_title@
foreign import ccall safe "hs_bindgen_e8ff0c4c1185b01c" hs_bindgen_e8ff0c4c1185b01c_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_title@
hs_bindgen_e8ff0c4c1185b01c ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_e8ff0c4c1185b01c =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_e8ff0c4c1185b01c_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Updates the title of the native window.

    [__@w@__]: The webview instance.

    [__@title@__]: The new title.

    __C declaration:__ @webview_set_title@

    __defined at:__ @api.h 126:29@

    __exported by:__ @webview\/webview.h@
-}
webview_set_title ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@title@__]: The new title.

          __C declaration:__ @title@
     -}
  -> IO Webview_error_t
webview_set_title = hs_bindgen_e8ff0c4c1185b01c

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_size@
foreign import ccall safe "hs_bindgen_c76fbfab4f559881" hs_bindgen_c76fbfab4f559881_base ::
     BG.Ptr BG.Void
  -> BG.CInt
  -> BG.CInt
  -> BG.CUInt
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_size@
hs_bindgen_c76fbfab4f559881 ::
     Webview_t
  -> BG.CInt
  -> BG.CInt
  -> Webview_hint_t
  -> IO Webview_error_t
hs_bindgen_c76fbfab4f559881 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_c76fbfab4f559881_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

{-| Updates the size of the native window.

    Remarks:

    * Subsequent calls to this function may behave inconsistently across different versions of GTK and windowing systems (X11/Wayland).

    * Using WEBVIEW_HINT_MAX for setting the maximum window size is not supported with GTK 4 because X11-specific functions such as gtk_window_set_geometry_hints were removed. This option has no effect when using GTK 4.

    [__@w@__]: The webview instance.

    [__@width@__]: New width.

    [__@height@__]: New height.

    [__@hints@__]: Size hints.

    __C declaration:__ @webview_set_size@

    __defined at:__ @api.h 144:29@

    __exported by:__ @webview\/webview.h@
-}
webview_set_size ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> BG.CInt
     {- ^

          [__@width@__]: New width.

          __C declaration:__ @width@
     -}
  -> BG.CInt
     {- ^

          [__@height@__]: New height.

          __C declaration:__ @height@
     -}
  -> Webview_hint_t
     {- ^

          [__@hints@__]: Size hints.

          __C declaration:__ @hints@
     -}
  -> IO Webview_error_t
webview_set_size = hs_bindgen_c76fbfab4f559881

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_navigate@
foreign import ccall safe "hs_bindgen_884ae06ecda3c256" hs_bindgen_884ae06ecda3c256_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_navigate@
hs_bindgen_884ae06ecda3c256 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_884ae06ecda3c256 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_884ae06ecda3c256_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Navigates webview to the given URL. URL may be a properly encoded data URI.

    Example:

    @
    webview_navigate(w, "https://github.com/webview/webview");
    webview_navigate(w, "data:text/html,%3Ch1%3EHello%3C%2Fh1%3E");
    webview_navigate(w, "data:text/html;base64,PGgxPkhlbGxvPC9oMT4=");
    @

    [__@w@__]: The webview instance.

    [__@url@__]: URL.

    __C declaration:__ @webview_navigate@

    __defined at:__ @api.h 160:29@

    __exported by:__ @webview\/webview.h@
-}
webview_navigate ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@url@__]: URL.

          __C declaration:__ @url@
     -}
  -> IO Webview_error_t
webview_navigate = hs_bindgen_884ae06ecda3c256

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_html@
foreign import ccall safe "hs_bindgen_a13bf572da9e1384" hs_bindgen_a13bf572da9e1384_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_set_html@
hs_bindgen_a13bf572da9e1384 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_a13bf572da9e1384 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_a13bf572da9e1384_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Load HTML content into the webview.

    Example:

    @
    webview_set_html(w, "<h1>Hello</h1>");
    @

    [__@w@__]: The webview instance.

    [__@html@__]: HTML content.

    __C declaration:__ @webview_set_html@

    __defined at:__ @api.h 173:29@

    __exported by:__ @webview\/webview.h@
-}
webview_set_html ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@html@__]: HTML content.

          __C declaration:__ @html@
     -}
  -> IO Webview_error_t
webview_set_html = hs_bindgen_a13bf572da9e1384

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_init@
foreign import ccall safe "hs_bindgen_521e873d09a4d7a5" hs_bindgen_521e873d09a4d7a5_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_init@
hs_bindgen_521e873d09a4d7a5 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_521e873d09a4d7a5 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_521e873d09a4d7a5_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Injects JavaScript code to be executed immediately upon loading a page. The code will be executed before @window.onload@ .

    [__@w@__]: The webview instance.

    [__@js@__]: JS content.

    __C declaration:__ @webview_init@

    __defined at:__ @api.h 182:29@

    __exported by:__ @webview\/webview.h@
-}
webview_init ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@js@__]: JS content.

          __C declaration:__ @js@
     -}
  -> IO Webview_error_t
webview_init = hs_bindgen_521e873d09a4d7a5

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_eval@
foreign import ccall safe "hs_bindgen_69fc8b7b4d230359" hs_bindgen_69fc8b7b4d230359_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_eval@
hs_bindgen_69fc8b7b4d230359 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_69fc8b7b4d230359 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_69fc8b7b4d230359_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Evaluates arbitrary JavaScript code.

    Use bindings if you need to communicate the result of the evaluation.

    [__@w@__]: The webview instance.

    [__@js@__]: JS content.

    __C declaration:__ @webview_eval@

    __defined at:__ @api.h 192:29@

    __exported by:__ @webview\/webview.h@
-}
webview_eval ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@js@__]: JS content.

          __C declaration:__ @js@
     -}
  -> IO Webview_error_t
webview_eval = hs_bindgen_69fc8b7b4d230359

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_bind@
foreign import ccall safe "hs_bindgen_c2b14124ccaaea79" hs_bindgen_c2b14124ccaaea79_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> BG.FunPtr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_bind@
hs_bindgen_c2b14124ccaaea79 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> BG.FunPtr (PtrConst.PtrConst BG.CChar -> PtrConst.PtrConst BG.CChar -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void
  -> IO Webview_error_t
hs_bindgen_c2b14124ccaaea79 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_c2b14124ccaaea79_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

{-| Binds a function pointer to a new global JavaScript function.

    Internally, JS glue code is injected to create the JS function by the given name. The callback function is passed a request identifier, a request string and a user-provided argument. The request string is a JSON array of the arguments passed to the JS function.

    [__@w@__]: The webview instance.

    [__@name@__]: Name of the JS function.

    [__@fn@__]: Callback function.

    [__@arg@__]: User argument.

    [__@WEBVIEW_ERROR_DUPLICATE@__]: A binding already exists with the specified name.

    __C declaration:__ @webview_bind@

    __defined at:__ @api.h 209:29@

    __exported by:__ @webview\/webview.h@
-}
webview_bind ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@name@__]: Name of the JS function.

          __C declaration:__ @name@
     -}
  -> BG.FunPtr (PtrConst.PtrConst BG.CChar -> PtrConst.PtrConst BG.CChar -> BG.Ptr BG.Void -> IO ())
     {- ^

          [__@fn@__]: Callback function.

          __C declaration:__ @fn@
     -}
  -> BG.Ptr BG.Void
     {- ^

          [__@arg@__]: User argument.

          __C declaration:__ @arg@
     -}
  -> IO Webview_error_t
webview_bind = hs_bindgen_c2b14124ccaaea79

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_unbind@
foreign import ccall safe "hs_bindgen_eecdb5b94cb92b3c" hs_bindgen_eecdb5b94cb92b3c_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_unbind@
hs_bindgen_eecdb5b94cb92b3c ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_eecdb5b94cb92b3c =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_eecdb5b94cb92b3c_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| Removes a binding created with @webview_bind()@ .

    [__@w@__]: The webview instance.

    [__@name@__]: Name of the binding.

    [__@WEBVIEW_ERROR_NOT_FOUND@__]: No binding exists with the specified name.

    __C declaration:__ @webview_unbind@

    __defined at:__ @api.h 221:29@

    __exported by:__ @webview\/webview.h@
-}
webview_unbind ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@name@__]: Name of the binding.

          __C declaration:__ @name@
     -}
  -> IO Webview_error_t
webview_unbind = hs_bindgen_eecdb5b94cb92b3c

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_return@
foreign import ccall safe "hs_bindgen_bd12679eb6e0f329" hs_bindgen_bd12679eb6e0f329_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> BG.CInt
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_return@
hs_bindgen_bd12679eb6e0f329 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> BG.CInt
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_bd12679eb6e0f329 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_bd12679eb6e0f329_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

{-| Responds to a binding call from the JS side.

    This function is safe to call from another thread.

    [__@w@__]: The webview instance.

    [__@id@__]: The identifier of the binding call. Pass along the value received in the binding handler (see @webview_bind()@ ).

    [__@status@__]: A status of zero tells the JS side that the binding call was successful; any other value indicates an error.

    [__@result@__]: The result of the binding call to be returned to the JS side. This must either be a valid JSON value or an empty string for the primitive JS value @undefined@ .

    __C declaration:__ @webview_return@

    __defined at:__ @api.h 237:29@

    __exported by:__ @webview\/webview.h@
-}
webview_return ::
     Webview_t
     {- ^

          [__@w@__]: The webview instance.

          __C declaration:__ @w@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@id@__]: The identifier of the binding call. Pass along the value received in the binding handler (see @webview_bind()@ ).

          __C declaration:__ @id@
     -}
  -> BG.CInt
     {- ^

          [__@status@__]: A status of zero tells the JS side that the binding call was successful; any other value indicates an error.

          __C declaration:__ @status@
     -}
  -> PtrConst.PtrConst BG.CChar
     {- ^

          [__@result@__]: The result of the binding call to be returned to the JS side. This must either be a valid JSON value or an empty string for the primitive JS value @undefined@ .

          __C declaration:__ @result@
     -}
  -> IO Webview_error_t
webview_return = hs_bindgen_bd12679eb6e0f329

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_version@
foreign import ccall safe "hs_bindgen_d9c157c58e92278e" hs_bindgen_d9c157c58e92278e_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Safe_webview_version@
hs_bindgen_d9c157c58e92278e :: IO (PtrConst.PtrConst Webview_version_info_t)
hs_bindgen_d9c157c58e92278e =
  fmap BG.fromFFIType hs_bindgen_d9c157c58e92278e_base

{-| Get the library's version information.

    @since 0.10

    __C declaration:__ @webview_version@

    __defined at:__ @api.h 245:43@

    __exported by:__ @webview\/webview.h@
-}
webview_version :: IO (PtrConst.PtrConst Webview_version_info_t)
webview_version = hs_bindgen_d9c157c58e92278e
