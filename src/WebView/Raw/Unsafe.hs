{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module WebView.Raw.Unsafe
    ( WebView.Raw.Unsafe.webview_create
    , WebView.Raw.Unsafe.webview_destroy
    , WebView.Raw.Unsafe.webview_run
    , WebView.Raw.Unsafe.webview_terminate
    , WebView.Raw.Unsafe.webview_dispatch
    , WebView.Raw.Unsafe.webview_get_window
    , WebView.Raw.Unsafe.webview_get_native_handle
    , WebView.Raw.Unsafe.webview_set_title
    , WebView.Raw.Unsafe.webview_set_size
    , WebView.Raw.Unsafe.webview_navigate
    , WebView.Raw.Unsafe.webview_set_html
    , WebView.Raw.Unsafe.webview_init
    , WebView.Raw.Unsafe.webview_eval
    , WebView.Raw.Unsafe.webview_bind
    , WebView.Raw.Unsafe.webview_unbind
    , WebView.Raw.Unsafe.webview_return
    , WebView.Raw.Unsafe.webview_version
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)
import WebView.Raw

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <webview/webview.h>"
  , "webview_t hs_bindgen_a5a8a94fcfc7c716 ("
  , "  signed int arg1,"
  , "  void *arg2"
  , ")"
  , "{"
  , "  return (webview_create)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_05c427a35c12d654 ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_destroy)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_8608f6bc8f77a97e ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_run)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_246ed776acecea2b ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_terminate)(arg1);"
  , "}"
  , "webview_error_t hs_bindgen_1c97d298cfd9383c ("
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
  , "void *hs_bindgen_5ef552e574675a11 ("
  , "  webview_t arg1"
  , ")"
  , "{"
  , "  return (webview_get_window)(arg1);"
  , "}"
  , "void *hs_bindgen_a3acd72e74fffd6f ("
  , "  webview_t arg1,"
  , "  webview_native_handle_kind_t arg2"
  , ")"
  , "{"
  , "  return (webview_get_native_handle)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_d7a80634981704d1 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_set_title)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_b53fe9b785381883 ("
  , "  webview_t arg1,"
  , "  signed int arg2,"
  , "  signed int arg3,"
  , "  webview_hint_t arg4"
  , ")"
  , "{"
  , "  return (webview_set_size)(arg1, arg2, arg3, arg4);"
  , "}"
  , "webview_error_t hs_bindgen_a0e5409509a601e2 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_navigate)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_08879dae7c6c89ec ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_set_html)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_bff3d11bcab99ff3 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_init)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_10609e3d8c598556 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_eval)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_e0867e465092ecf4 ("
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
  , "webview_error_t hs_bindgen_f61127d6b8a15df3 ("
  , "  webview_t arg1,"
  , "  char const *arg2"
  , ")"
  , "{"
  , "  return (webview_unbind)(arg1, arg2);"
  , "}"
  , "webview_error_t hs_bindgen_bdea3bfb115985a2 ("
  , "  webview_t arg1,"
  , "  char const *arg2,"
  , "  signed int arg3,"
  , "  char const *arg4"
  , ")"
  , "{"
  , "  return (webview_return)(arg1, arg2, arg3, arg4);"
  , "}"
  , "webview_version_info_t const *hs_bindgen_21d642e62f73e8ee (void)"
  , "{"
  , "  return (webview_version)();"
  , "}"
  ]))

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_create@
foreign import ccall unsafe "hs_bindgen_a5a8a94fcfc7c716" hs_bindgen_a5a8a94fcfc7c716_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_create@
hs_bindgen_a5a8a94fcfc7c716 ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO Webview_t
hs_bindgen_a5a8a94fcfc7c716 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_a5a8a94fcfc7c716_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_create = hs_bindgen_a5a8a94fcfc7c716

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_destroy@
foreign import ccall unsafe "hs_bindgen_05c427a35c12d654" hs_bindgen_05c427a35c12d654_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_destroy@
hs_bindgen_05c427a35c12d654 ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_05c427a35c12d654 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_05c427a35c12d654_base (BG.toFFIType x0))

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
webview_destroy = hs_bindgen_05c427a35c12d654

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_run@
foreign import ccall unsafe "hs_bindgen_8608f6bc8f77a97e" hs_bindgen_8608f6bc8f77a97e_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_run@
hs_bindgen_8608f6bc8f77a97e ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_8608f6bc8f77a97e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_8608f6bc8f77a97e_base (BG.toFFIType x0))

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
webview_run = hs_bindgen_8608f6bc8f77a97e

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_terminate@
foreign import ccall unsafe "hs_bindgen_246ed776acecea2b" hs_bindgen_246ed776acecea2b_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_terminate@
hs_bindgen_246ed776acecea2b ::
     Webview_t
  -> IO Webview_error_t
hs_bindgen_246ed776acecea2b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_246ed776acecea2b_base (BG.toFFIType x0))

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
webview_terminate = hs_bindgen_246ed776acecea2b

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_dispatch@
foreign import ccall unsafe "hs_bindgen_1c97d298cfd9383c" hs_bindgen_1c97d298cfd9383c_base ::
     BG.Ptr BG.Void
  -> BG.FunPtr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_dispatch@
hs_bindgen_1c97d298cfd9383c ::
     Webview_t
  -> BG.FunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void
  -> IO Webview_error_t
hs_bindgen_1c97d298cfd9383c =
  \x0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_1c97d298cfd9383c_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2))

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
webview_dispatch = hs_bindgen_1c97d298cfd9383c

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_get_window@
foreign import ccall unsafe "hs_bindgen_5ef552e574675a11" hs_bindgen_5ef552e574675a11_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_get_window@
hs_bindgen_5ef552e574675a11 ::
     Webview_t
  -> IO (BG.Ptr BG.Void)
hs_bindgen_5ef552e574675a11 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_5ef552e574675a11_base (BG.toFFIType x0))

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
webview_get_window = hs_bindgen_5ef552e574675a11

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_get_native_handle@
foreign import ccall unsafe "hs_bindgen_a3acd72e74fffd6f" hs_bindgen_a3acd72e74fffd6f_base ::
     BG.Ptr BG.Void
  -> BG.CUInt
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_get_native_handle@
hs_bindgen_a3acd72e74fffd6f ::
     Webview_t
  -> Webview_native_handle_kind_t
  -> IO (BG.Ptr BG.Void)
hs_bindgen_a3acd72e74fffd6f =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_a3acd72e74fffd6f_base (BG.toFFIType x0) (BG.toFFIType x1))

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
  hs_bindgen_a3acd72e74fffd6f

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_title@
foreign import ccall unsafe "hs_bindgen_d7a80634981704d1" hs_bindgen_d7a80634981704d1_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_title@
hs_bindgen_d7a80634981704d1 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_d7a80634981704d1 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_d7a80634981704d1_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_set_title = hs_bindgen_d7a80634981704d1

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_size@
foreign import ccall unsafe "hs_bindgen_b53fe9b785381883" hs_bindgen_b53fe9b785381883_base ::
     BG.Ptr BG.Void
  -> BG.CInt
  -> BG.CInt
  -> BG.CUInt
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_size@
hs_bindgen_b53fe9b785381883 ::
     Webview_t
  -> BG.CInt
  -> BG.CInt
  -> Webview_hint_t
  -> IO Webview_error_t
hs_bindgen_b53fe9b785381883 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_b53fe9b785381883_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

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
webview_set_size = hs_bindgen_b53fe9b785381883

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_navigate@
foreign import ccall unsafe "hs_bindgen_a0e5409509a601e2" hs_bindgen_a0e5409509a601e2_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_navigate@
hs_bindgen_a0e5409509a601e2 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_a0e5409509a601e2 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_a0e5409509a601e2_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_navigate = hs_bindgen_a0e5409509a601e2

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_html@
foreign import ccall unsafe "hs_bindgen_08879dae7c6c89ec" hs_bindgen_08879dae7c6c89ec_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_set_html@
hs_bindgen_08879dae7c6c89ec ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_08879dae7c6c89ec =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_08879dae7c6c89ec_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_set_html = hs_bindgen_08879dae7c6c89ec

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_init@
foreign import ccall unsafe "hs_bindgen_bff3d11bcab99ff3" hs_bindgen_bff3d11bcab99ff3_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_init@
hs_bindgen_bff3d11bcab99ff3 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_bff3d11bcab99ff3 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_bff3d11bcab99ff3_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_init = hs_bindgen_bff3d11bcab99ff3

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_eval@
foreign import ccall unsafe "hs_bindgen_10609e3d8c598556" hs_bindgen_10609e3d8c598556_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_eval@
hs_bindgen_10609e3d8c598556 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_10609e3d8c598556 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_10609e3d8c598556_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_eval = hs_bindgen_10609e3d8c598556

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_bind@
foreign import ccall unsafe "hs_bindgen_e0867e465092ecf4" hs_bindgen_e0867e465092ecf4_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> BG.FunPtr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_bind@
hs_bindgen_e0867e465092ecf4 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> BG.FunPtr (PtrConst.PtrConst BG.CChar -> PtrConst.PtrConst BG.CChar -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void
  -> IO Webview_error_t
hs_bindgen_e0867e465092ecf4 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_e0867e465092ecf4_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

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
webview_bind = hs_bindgen_e0867e465092ecf4

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_unbind@
foreign import ccall unsafe "hs_bindgen_f61127d6b8a15df3" hs_bindgen_f61127d6b8a15df3_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_unbind@
hs_bindgen_f61127d6b8a15df3 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_f61127d6b8a15df3 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_f61127d6b8a15df3_base (BG.toFFIType x0) (BG.toFFIType x1))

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
webview_unbind = hs_bindgen_f61127d6b8a15df3

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_return@
foreign import ccall unsafe "hs_bindgen_bdea3bfb115985a2" hs_bindgen_bdea3bfb115985a2_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> BG.CInt
  -> BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_return@
hs_bindgen_bdea3bfb115985a2 ::
     Webview_t
  -> PtrConst.PtrConst BG.CChar
  -> BG.CInt
  -> PtrConst.PtrConst BG.CChar
  -> IO Webview_error_t
hs_bindgen_bdea3bfb115985a2 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_bdea3bfb115985a2_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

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
webview_return = hs_bindgen_bdea3bfb115985a2

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_version@
foreign import ccall unsafe "hs_bindgen_21d642e62f73e8ee" hs_bindgen_21d642e62f73e8ee_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @io_github_micharied_hswebview_WebView.Raw_Unsafe_webview_version@
hs_bindgen_21d642e62f73e8ee :: IO (PtrConst.PtrConst Webview_version_info_t)
hs_bindgen_21d642e62f73e8ee =
  fmap BG.fromFFIType hs_bindgen_21d642e62f73e8ee_base

{-| Get the library's version information.

    @since 0.10

    __C declaration:__ @webview_version@

    __defined at:__ @api.h 245:43@

    __exported by:__ @webview\/webview.h@
-}
webview_version :: IO (PtrConst.PtrConst Webview_version_info_t)
webview_version = hs_bindgen_21d642e62f73e8ee
