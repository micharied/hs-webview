{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

module WebView.Raw
    ( WebView.Raw.Webview_error_t(..)
    , pattern WebView.Raw.WEBVIEW_ERROR_MISSING_DEPENDENCY
    , pattern WebView.Raw.WEBVIEW_ERROR_CANCELED
    , pattern WebView.Raw.WEBVIEW_ERROR_INVALID_STATE
    , pattern WebView.Raw.WEBVIEW_ERROR_INVALID_ARGUMENT
    , pattern WebView.Raw.WEBVIEW_ERROR_UNSPECIFIED
    , pattern WebView.Raw.WEBVIEW_ERROR_OK
    , pattern WebView.Raw.WEBVIEW_ERROR_DUPLICATE
    , pattern WebView.Raw.WEBVIEW_ERROR_NOT_FOUND
    , WebView.Raw.Webview_version_t(..)
    , WebView.Raw.Webview_version_info_t(..)
    , WebView.Raw.Webview_t(..)
    , WebView.Raw.Webview_native_handle_kind_t(..)
    , pattern WebView.Raw.WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW
    , pattern WebView.Raw.WEBVIEW_NATIVE_HANDLE_KIND_UI_WIDGET
    , pattern WebView.Raw.WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER
    , WebView.Raw.Webview_hint_t(..)
    , pattern WebView.Raw.WEBVIEW_HINT_NONE
    , pattern WebView.Raw.WEBVIEW_HINT_MIN
    , pattern WebView.Raw.WEBVIEW_HINT_MAX
    , pattern WebView.Raw.WEBVIEW_HINT_FIXED
    )
  where

import qualified HsBindgen.Runtime.CEnum as CEnum
import qualified HsBindgen.Runtime.ConstantArray as CA
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), (>>), Eq, IO, Int, Ord, Read, Show, fmap, pure, type (~))

{-| Error codes returned to callers of the API.

    The following codes are commonly used in the library:

    * @WEBVIEW_ERROR_OK@

    * @WEBVIEW_ERROR_UNSPECIFIED@

    * @WEBVIEW_ERROR_INVALID_ARGUMENT@

    * @WEBVIEW_ERROR_INVALID_STATE@

    With the exception of @WEBVIEW_ERROR_OK@ which is normally expected, the other common codes do not normally need to be handled specifically. Refer to specific functions regarding handling of other codes.

    __C declaration:__ @enum webview_error_t@

    __defined at:__ @errors.h 45:9@

    __exported by:__ @webview\/webview.h@
-}
newtype Webview_error_t = Webview_error_t
  { unwrapWebview_error_t :: BG.CInt
  }
  deriving stock (Eq, BG.Generic, Ord)
  deriving newtype (BG.Bitfield, BG.HasFFIType)

instance Marshal.StaticSize Webview_error_t where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Webview_error_t where

  readRaw =
    \ptr0 ->
          pure Webview_error_t
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw Webview_error_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Webview_error_t unwrapWebview_error_t2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapWebview_error_t2

deriving via Marshal.EquivStorable Webview_error_t instance BG.Storable Webview_error_t

deriving via BG.CInt instance BG.Prim Webview_error_t

instance CEnum.CEnum Webview_error_t where

  type CEnumZ Webview_error_t = BG.CInt

  toCEnum = Webview_error_t

  fromCEnum = BG.getField @"unwrapWebview_error_t"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [ (-5, BG.singleton "WEBVIEW_ERROR_MISSING_DEPENDENCY")
                                   , (-4, BG.singleton "WEBVIEW_ERROR_CANCELED")
                                   , (-3, BG.singleton "WEBVIEW_ERROR_INVALID_STATE")
                                   , (-2, BG.singleton "WEBVIEW_ERROR_INVALID_ARGUMENT")
                                   , (-1, BG.singleton "WEBVIEW_ERROR_UNSPECIFIED")
                                   , (0, BG.singleton "WEBVIEW_ERROR_OK")
                                   , (1, BG.singleton "WEBVIEW_ERROR_DUPLICATE")
                                   , (2, BG.singleton "WEBVIEW_ERROR_NOT_FOUND")
                                   ]

  showsUndeclared =
    CEnum.showsWrappedUndeclared "Webview_error_t"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "Webview_error_t"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum Webview_error_t where

  minDeclaredValue = WEBVIEW_ERROR_MISSING_DEPENDENCY

  maxDeclaredValue = WEBVIEW_ERROR_NOT_FOUND

instance Show Webview_error_t where

  showsPrec = CEnum.shows

instance Read Webview_error_t where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "unwrapWebview_error_t" Webview_error_t ty where

  hasField =
    \x0 ->
      ( \y1 -> Webview_error_t {unwrapWebview_error_t = y1}
      , BG.getField @"unwrapWebview_error_t" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "unwrapWebview_error_t" (BG.Ptr Webview_error_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapWebview_error_t")

instance HasCField.HasCField Webview_error_t "unwrapWebview_error_t" where

  type CFieldType Webview_error_t "unwrapWebview_error_t" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| Missing dependency.

    __C declaration:__ @WEBVIEW_ERROR_MISSING_DEPENDENCY@

    __defined at:__ @errors.h 47:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_MISSING_DEPENDENCY :: Webview_error_t
pattern WEBVIEW_ERROR_MISSING_DEPENDENCY = Webview_error_t (-5)

{-| Operation canceled.

    __C declaration:__ @WEBVIEW_ERROR_CANCELED@

    __defined at:__ @errors.h 49:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_CANCELED :: Webview_error_t
pattern WEBVIEW_ERROR_CANCELED = Webview_error_t (-4)

{-| Invalid state detected.

    __C declaration:__ @WEBVIEW_ERROR_INVALID_STATE@

    __defined at:__ @errors.h 51:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_INVALID_STATE :: Webview_error_t
pattern WEBVIEW_ERROR_INVALID_STATE = Webview_error_t (-3)

{-| One or more invalid arguments have been specified e.g. in a function call.

    __C declaration:__ @WEBVIEW_ERROR_INVALID_ARGUMENT@

    __defined at:__ @errors.h 53:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_INVALID_ARGUMENT :: Webview_error_t
pattern WEBVIEW_ERROR_INVALID_ARGUMENT = Webview_error_t (-2)

{-| An unspecified error occurred. A more specific error code may be needed.

    __C declaration:__ @WEBVIEW_ERROR_UNSPECIFIED@

    __defined at:__ @errors.h 55:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_UNSPECIFIED :: Webview_error_t
pattern WEBVIEW_ERROR_UNSPECIFIED = Webview_error_t (-1)

{-| OK/Success. Functions that return error codes will typically return this to signify successful operations.

    __C declaration:__ @WEBVIEW_ERROR_OK@

    __defined at:__ @errors.h 58:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_OK :: Webview_error_t
pattern WEBVIEW_ERROR_OK = Webview_error_t 0

{-| Signifies that something already exists.

    __C declaration:__ @WEBVIEW_ERROR_DUPLICATE@

    __defined at:__ @errors.h 60:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_DUPLICATE :: Webview_error_t
pattern WEBVIEW_ERROR_DUPLICATE = Webview_error_t 1

{-| Signifies that something does not exist.

    __C declaration:__ @WEBVIEW_ERROR_NOT_FOUND@

    __defined at:__ @errors.h 62:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_ERROR_NOT_FOUND :: Webview_error_t
pattern WEBVIEW_ERROR_NOT_FOUND = Webview_error_t 2

{-| Holds the elements of a MAJOR.MINOR.PATCH version number.

    __C declaration:__ @struct webview_version_t@

    __defined at:__ @types.h 30:9@

    __exported by:__ @webview\/webview.h@
-}
data Webview_version_t = Webview_version_t
  { webview_version_t_major :: BG.CUInt
    {- ^ Major version.

         __C declaration:__ @major@

         __defined at:__ @types.h 32:16@

         __exported by:__ @webview\/webview.h@
    -}
  , webview_version_t_minor :: BG.CUInt
    {- ^ Minor version.

         __C declaration:__ @minor@

         __defined at:__ @types.h 34:16@

         __exported by:__ @webview\/webview.h@
    -}
  , webview_version_t_patch :: BG.CUInt
    {- ^ Patch version.

         __C declaration:__ @patch@

         __defined at:__ @types.h 36:16@

         __exported by:__ @webview\/webview.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Webview_version_t where

  staticSizeOf = \_ -> (12 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Webview_version_t where

  readRaw =
    \ptr0 ->
          pure Webview_version_t
      <*> HasCField.readRaw (BG.Proxy @"webview_version_t_major") ptr0
      <*> HasCField.readRaw (BG.Proxy @"webview_version_t_minor") ptr0
      <*> HasCField.readRaw (BG.Proxy @"webview_version_t_patch") ptr0

instance Marshal.WriteRaw Webview_version_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Webview_version_t
            webview_version_t_major2
            webview_version_t_minor3
            webview_version_t_patch4 ->
                 HasCField.writeRaw (BG.Proxy @"webview_version_t_major") ptr0 webview_version_t_major2
              >> HasCField.writeRaw (BG.Proxy @"webview_version_t_minor") ptr0 webview_version_t_minor3
              >> HasCField.writeRaw (BG.Proxy @"webview_version_t_patch") ptr0 webview_version_t_patch4

deriving via Marshal.EquivStorable Webview_version_t instance BG.Storable Webview_version_t

deriving via Struct.IsStructViaReadRaw Webview_version_t instance Struct.IsStruct Webview_version_t

{-| Major version.

    __C declaration:__ @major@

    __defined at:__ @types.h 32:16@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "webview_version_t_major" Webview_version_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_t { webview_version_t_major = y1
                            , webview_version_t_minor = BG.getField @"webview_version_t_minor" x0
                            , webview_version_t_patch = BG.getField @"webview_version_t_patch" x0
                            }
      , BG.getField @"webview_version_t_major" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "webview_version_t_major" (BG.Ptr Webview_version_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_t_major")

instance HasCField.HasCField Webview_version_t "webview_version_t_major" where

  type CFieldType Webview_version_t "webview_version_t_major" =
    BG.CUInt

  offset# = \_ -> \_ -> 0

{-| Minor version.

    __C declaration:__ @minor@

    __defined at:__ @types.h 34:16@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "webview_version_t_minor" Webview_version_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_t { webview_version_t_minor = y1
                            , webview_version_t_major = BG.getField @"webview_version_t_major" x0
                            , webview_version_t_patch = BG.getField @"webview_version_t_patch" x0
                            }
      , BG.getField @"webview_version_t_minor" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "webview_version_t_minor" (BG.Ptr Webview_version_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_t_minor")

instance HasCField.HasCField Webview_version_t "webview_version_t_minor" where

  type CFieldType Webview_version_t "webview_version_t_minor" =
    BG.CUInt

  offset# = \_ -> \_ -> 4

{-| Patch version.

    __C declaration:__ @patch@

    __defined at:__ @types.h 36:16@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "webview_version_t_patch" Webview_version_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_t { webview_version_t_patch = y1
                            , webview_version_t_major = BG.getField @"webview_version_t_major" x0
                            , webview_version_t_minor = BG.getField @"webview_version_t_minor" x0
                            }
      , BG.getField @"webview_version_t_patch" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "webview_version_t_patch" (BG.Ptr Webview_version_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_t_patch")

instance HasCField.HasCField Webview_version_t "webview_version_t_patch" where

  type CFieldType Webview_version_t "webview_version_t_patch" =
    BG.CUInt

  offset# = \_ -> \_ -> 8

{-| Holds the library's version information.

    __C declaration:__ @struct webview_version_info_t@

    __defined at:__ @types.h 40:9@

    __exported by:__ @webview\/webview.h@
-}
data Webview_version_info_t = Webview_version_info_t
  { webview_version_info_t_version :: Webview_version_t
    {- ^ The elements of the version number.

         __C declaration:__ @version@

         __defined at:__ @types.h 42:21@

         __exported by:__ @webview\/webview.h@
    -}
  , webview_version_info_t_version_number :: CA.ConstantArray 32 BG.CChar
    {- ^ SemVer 2.0.0 version number in MAJOR.MINOR.PATCH format.

         __C declaration:__ @version_number@

         __defined at:__ @types.h 44:8@

         __exported by:__ @webview\/webview.h@
    -}
  , webview_version_info_t_pre_release :: CA.ConstantArray 48 BG.CChar
    {- ^ SemVer 2.0.0 pre-release labels prefixed with "-" if specified, otherwise an empty string.

         __C declaration:__ @pre_release@

         __defined at:__ @types.h 47:8@

         __exported by:__ @webview\/webview.h@
    -}
  , webview_version_info_t_build_metadata :: CA.ConstantArray 48 BG.CChar
    {- ^ SemVer 2.0.0 build metadata prefixed with "+", otherwise an empty string.

         __C declaration:__ @build_metadata@

         __defined at:__ @types.h 49:8@

         __exported by:__ @webview\/webview.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Webview_version_info_t where

  staticSizeOf = \_ -> (140 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Webview_version_info_t where

  readRaw =
    \ptr0 ->
          pure Webview_version_info_t
      <*> HasCField.readRaw (BG.Proxy @"webview_version_info_t_version") ptr0
      <*> HasCField.readRaw (BG.Proxy @"webview_version_info_t_version_number") ptr0
      <*> HasCField.readRaw (BG.Proxy @"webview_version_info_t_pre_release") ptr0
      <*> HasCField.readRaw (BG.Proxy @"webview_version_info_t_build_metadata") ptr0

instance Marshal.WriteRaw Webview_version_info_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Webview_version_info_t
            webview_version_info_t_version2
            webview_version_info_t_version_number3
            webview_version_info_t_pre_release4
            webview_version_info_t_build_metadata5 ->
                 HasCField.writeRaw (BG.Proxy @"webview_version_info_t_version") ptr0 webview_version_info_t_version2
              >> HasCField.writeRaw (BG.Proxy @"webview_version_info_t_version_number") ptr0 webview_version_info_t_version_number3
              >> HasCField.writeRaw (BG.Proxy @"webview_version_info_t_pre_release") ptr0 webview_version_info_t_pre_release4
              >> HasCField.writeRaw (BG.Proxy @"webview_version_info_t_build_metadata") ptr0 webview_version_info_t_build_metadata5

deriving via Marshal.EquivStorable Webview_version_info_t instance BG.Storable Webview_version_info_t

deriving via Struct.IsStructViaReadRaw Webview_version_info_t instance Struct.IsStruct Webview_version_info_t

{-| The elements of the version number.

    __C declaration:__ @version@

    __defined at:__ @types.h 42:21@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ Webview_version_t
         ) => BG.CompatHasField.HasField "webview_version_info_t_version" Webview_version_info_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_info_t { webview_version_info_t_version = y1
                                 , webview_version_info_t_version_number = BG.getField @"webview_version_info_t_version_number" x0
                                 , webview_version_info_t_pre_release = BG.getField @"webview_version_info_t_pre_release" x0
                                 , webview_version_info_t_build_metadata = BG.getField @"webview_version_info_t_build_metadata" x0
                                 }
      , BG.getField @"webview_version_info_t_version" x0
      )

instance ( ty ~ Webview_version_t
         ) => BG.HasField "webview_version_info_t_version" (BG.Ptr Webview_version_info_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_info_t_version")

instance HasCField.HasCField Webview_version_info_t "webview_version_info_t_version" where

  type CFieldType Webview_version_info_t "webview_version_info_t_version" =
    Webview_version_t

  offset# = \_ -> \_ -> 0

{-| SemVer 2.0.0 version number in MAJOR.MINOR.PATCH format.

    __C declaration:__ @version_number@

    __defined at:__ @types.h 44:8@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ CA.ConstantArray 32 BG.CChar
         ) => BG.CompatHasField.HasField "webview_version_info_t_version_number" Webview_version_info_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_info_t { webview_version_info_t_version_number = y1
                                 , webview_version_info_t_version = BG.getField @"webview_version_info_t_version" x0
                                 , webview_version_info_t_pre_release = BG.getField @"webview_version_info_t_pre_release" x0
                                 , webview_version_info_t_build_metadata = BG.getField @"webview_version_info_t_build_metadata" x0
                                 }
      , BG.getField @"webview_version_info_t_version_number" x0
      )

instance ( ty ~ CA.ConstantArray 32 BG.CChar
         ) => BG.HasField "webview_version_info_t_version_number" (BG.Ptr Webview_version_info_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_info_t_version_number")

instance HasCField.HasCField Webview_version_info_t "webview_version_info_t_version_number" where

  type CFieldType Webview_version_info_t "webview_version_info_t_version_number" =
    CA.ConstantArray 32 BG.CChar

  offset# = \_ -> \_ -> 12

{-| SemVer 2.0.0 pre-release labels prefixed with "-" if specified, otherwise an empty string.

    __C declaration:__ @pre_release@

    __defined at:__ @types.h 47:8@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ CA.ConstantArray 48 BG.CChar
         ) => BG.CompatHasField.HasField "webview_version_info_t_pre_release" Webview_version_info_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_info_t { webview_version_info_t_pre_release = y1
                                 , webview_version_info_t_version = BG.getField @"webview_version_info_t_version" x0
                                 , webview_version_info_t_version_number = BG.getField @"webview_version_info_t_version_number" x0
                                 , webview_version_info_t_build_metadata = BG.getField @"webview_version_info_t_build_metadata" x0
                                 }
      , BG.getField @"webview_version_info_t_pre_release" x0
      )

instance ( ty ~ CA.ConstantArray 48 BG.CChar
         ) => BG.HasField "webview_version_info_t_pre_release" (BG.Ptr Webview_version_info_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_info_t_pre_release")

instance HasCField.HasCField Webview_version_info_t "webview_version_info_t_pre_release" where

  type CFieldType Webview_version_info_t "webview_version_info_t_pre_release" =
    CA.ConstantArray 48 BG.CChar

  offset# = \_ -> \_ -> 44

{-| SemVer 2.0.0 build metadata prefixed with "+", otherwise an empty string.

    __C declaration:__ @build_metadata@

    __defined at:__ @types.h 49:8@

    __exported by:__ @webview\/webview.h@
-}
instance ( ty ~ CA.ConstantArray 48 BG.CChar
         ) => BG.CompatHasField.HasField "webview_version_info_t_build_metadata" Webview_version_info_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_version_info_t { webview_version_info_t_build_metadata = y1
                                 , webview_version_info_t_version = BG.getField @"webview_version_info_t_version" x0
                                 , webview_version_info_t_version_number = BG.getField @"webview_version_info_t_version_number" x0
                                 , webview_version_info_t_pre_release = BG.getField @"webview_version_info_t_pre_release" x0
                                 }
      , BG.getField @"webview_version_info_t_build_metadata" x0
      )

instance ( ty ~ CA.ConstantArray 48 BG.CChar
         ) => BG.HasField "webview_version_info_t_build_metadata" (BG.Ptr Webview_version_info_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"webview_version_info_t_build_metadata")

instance HasCField.HasCField Webview_version_info_t "webview_version_info_t_build_metadata" where

  type CFieldType Webview_version_info_t "webview_version_info_t_build_metadata" =
    CA.ConstantArray 48 BG.CChar

  offset# = \_ -> \_ -> 92

{-| Pointer to a webview instance.

    __C declaration:__ @webview_t@

    __defined at:__ @types.h 53:15@

    __exported by:__ @webview\/webview.h@
-}
newtype Webview_t = Webview_t
  { unwrapWebview_t :: BG.Ptr BG.Void
  }
  deriving stock (Eq, BG.Generic, Ord, Show)
  deriving newtype
    ( BG.HasFFIType
    , Marshal.ReadRaw
    , Marshal.StaticSize
    , BG.Storable
    , Marshal.WriteRaw
    )

instance ( ty ~ BG.Ptr BG.Void
         ) => BG.CompatHasField.HasField "unwrapWebview_t" Webview_t ty where

  hasField =
    \x0 ->
      (\y1 ->
         Webview_t {unwrapWebview_t = y1}, BG.getField @"unwrapWebview_t" x0)

instance ( ty ~ BG.Ptr BG.Void
         ) => BG.HasField "unwrapWebview_t" (BG.Ptr Webview_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapWebview_t")

instance HasCField.HasCField Webview_t "unwrapWebview_t" where

  type CFieldType Webview_t "unwrapWebview_t" =
    BG.Ptr BG.Void

  offset# = \_ -> \_ -> 0

{-| Native handle kind. The actual type depends on the backend.

    __C declaration:__ @enum webview_native_handle_kind_t@

    __defined at:__ @types.h 56:9@

    __exported by:__ @webview\/webview.h@
-}
newtype Webview_native_handle_kind_t = Webview_native_handle_kind_t
  { unwrapWebview_native_handle_kind_t :: BG.CUInt
  }
  deriving stock (Eq, BG.Generic, Ord)
  deriving newtype (BG.Bitfield, BG.HasFFIType)

instance Marshal.StaticSize Webview_native_handle_kind_t where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Webview_native_handle_kind_t where

  readRaw =
    \ptr0 ->
          pure Webview_native_handle_kind_t
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw Webview_native_handle_kind_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Webview_native_handle_kind_t unwrapWebview_native_handle_kind_t2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapWebview_native_handle_kind_t2

deriving via Marshal.EquivStorable Webview_native_handle_kind_t instance BG.Storable Webview_native_handle_kind_t

deriving via BG.CUInt instance BG.Prim Webview_native_handle_kind_t

instance CEnum.CEnum Webview_native_handle_kind_t where

  type CEnumZ Webview_native_handle_kind_t = BG.CUInt

  toCEnum = Webview_native_handle_kind_t

  fromCEnum =
    BG.getField @"unwrapWebview_native_handle_kind_t"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [ (0, BG.singleton "WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW")
                                   , (1, BG.singleton "WEBVIEW_NATIVE_HANDLE_KIND_UI_WIDGET")
                                   , (2, BG.singleton "WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER")
                                   ]

  showsUndeclared =
    CEnum.showsWrappedUndeclared "Webview_native_handle_kind_t"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "Webview_native_handle_kind_t"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum Webview_native_handle_kind_t where

  minDeclaredValue =
    WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW

  maxDeclaredValue =
    WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER

instance Show Webview_native_handle_kind_t where

  showsPrec = CEnum.shows

instance Read Webview_native_handle_kind_t where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "unwrapWebview_native_handle_kind_t" Webview_native_handle_kind_t ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Webview_native_handle_kind_t {unwrapWebview_native_handle_kind_t = y1}
      , BG.getField @"unwrapWebview_native_handle_kind_t" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "unwrapWebview_native_handle_kind_t" (BG.Ptr Webview_native_handle_kind_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapWebview_native_handle_kind_t")

instance HasCField.HasCField Webview_native_handle_kind_t "unwrapWebview_native_handle_kind_t" where

  type CFieldType Webview_native_handle_kind_t "unwrapWebview_native_handle_kind_t" =
    BG.CUInt

  offset# = \_ -> \_ -> 0

{-| Top-level window. @GtkWindow@ pointer (GTK), @NSWindow@ pointer (Cocoa) or @HWND@ (Win32).

    __C declaration:__ @WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW@

    __defined at:__ @types.h 59:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW :: Webview_native_handle_kind_t
pattern WEBVIEW_NATIVE_HANDLE_KIND_UI_WINDOW = Webview_native_handle_kind_t 0

{-| Browser widget. @GtkWidget@ pointer (GTK), @NSView@ pointer (Cocoa) or @HWND@ (Win32).

    __C declaration:__ @WEBVIEW_NATIVE_HANDLE_KIND_UI_WIDGET@

    __defined at:__ @types.h 62:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_NATIVE_HANDLE_KIND_UI_WIDGET :: Webview_native_handle_kind_t
pattern WEBVIEW_NATIVE_HANDLE_KIND_UI_WIDGET = Webview_native_handle_kind_t 1

{-| Browser controller. @WebKitWebView@ pointer (WebKitGTK), @WKWebView@ pointer (Cocoa/WebKit) or @ICoreWebView2Controller@ pointer (Win32/WebView2).

    __C declaration:__ @WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER@

    __defined at:__ @types.h 66:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER :: Webview_native_handle_kind_t
pattern WEBVIEW_NATIVE_HANDLE_KIND_BROWSER_CONTROLLER = Webview_native_handle_kind_t 2

{-| Window size hints.

    __C declaration:__ @enum webview_hint_t@

    __defined at:__ @types.h 70:9@

    __exported by:__ @webview\/webview.h@
-}
newtype Webview_hint_t = Webview_hint_t
  { unwrapWebview_hint_t :: BG.CUInt
  }
  deriving stock (Eq, BG.Generic, Ord)
  deriving newtype (BG.Bitfield, BG.HasFFIType)

instance Marshal.StaticSize Webview_hint_t where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Webview_hint_t where

  readRaw =
    \ptr0 ->
          pure Webview_hint_t
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw Webview_hint_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Webview_hint_t unwrapWebview_hint_t2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapWebview_hint_t2

deriving via Marshal.EquivStorable Webview_hint_t instance BG.Storable Webview_hint_t

deriving via BG.CUInt instance BG.Prim Webview_hint_t

instance CEnum.CEnum Webview_hint_t where

  type CEnumZ Webview_hint_t = BG.CUInt

  toCEnum = Webview_hint_t

  fromCEnum = BG.getField @"unwrapWebview_hint_t"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [ (0, BG.singleton "WEBVIEW_HINT_NONE")
                                   , (1, BG.singleton "WEBVIEW_HINT_MIN")
                                   , (2, BG.singleton "WEBVIEW_HINT_MAX")
                                   , (3, BG.singleton "WEBVIEW_HINT_FIXED")
                                   ]

  showsUndeclared =
    CEnum.showsWrappedUndeclared "Webview_hint_t"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "Webview_hint_t"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum Webview_hint_t where

  minDeclaredValue = WEBVIEW_HINT_NONE

  maxDeclaredValue = WEBVIEW_HINT_FIXED

instance Show Webview_hint_t where

  showsPrec = CEnum.shows

instance Read Webview_hint_t where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "unwrapWebview_hint_t" Webview_hint_t ty where

  hasField =
    \x0 ->
      ( \y1 -> Webview_hint_t {unwrapWebview_hint_t = y1}
      , BG.getField @"unwrapWebview_hint_t" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "unwrapWebview_hint_t" (BG.Ptr Webview_hint_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapWebview_hint_t")

instance HasCField.HasCField Webview_hint_t "unwrapWebview_hint_t" where

  type CFieldType Webview_hint_t "unwrapWebview_hint_t" =
    BG.CUInt

  offset# = \_ -> \_ -> 0

{-| Width and height are default size.

    __C declaration:__ @WEBVIEW_HINT_NONE@

    __defined at:__ @types.h 72:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_HINT_NONE :: Webview_hint_t
pattern WEBVIEW_HINT_NONE = Webview_hint_t 0

{-| Width and height are minimum bounds.

    __C declaration:__ @WEBVIEW_HINT_MIN@

    __defined at:__ @types.h 74:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_HINT_MIN :: Webview_hint_t
pattern WEBVIEW_HINT_MIN = Webview_hint_t 1

{-| Width and height are maximum bounds.

    __C declaration:__ @WEBVIEW_HINT_MAX@

    __defined at:__ @types.h 76:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_HINT_MAX :: Webview_hint_t
pattern WEBVIEW_HINT_MAX = Webview_hint_t 2

{-| Window size can not be changed by a user.

    __C declaration:__ @WEBVIEW_HINT_FIXED@

    __defined at:__ @types.h 78:3@

    __exported by:__ @webview\/webview.h@
-}
pattern WEBVIEW_HINT_FIXED :: Webview_hint_t
pattern WEBVIEW_HINT_FIXED = Webview_hint_t 3

-- __unique:__ @instance ToFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_8bc34089d2b6c8f0_base ::
     (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()))

-- __unique:__ @instance ToFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())@
hs_bindgen_8bc34089d2b6c8f0 ::
     (Webview_t -> BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (Webview_t -> BG.Ptr BG.Void -> IO ()))
hs_bindgen_8bc34089d2b6c8f0 =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_8bc34089d2b6c8f0_base (\x1 ->
                                                            \x2 ->
                                                              fun0 (BG.fromFFIType x1) (BG.fromFFIType x2)))

-- __unique:__ @instance FromFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_2da0a364ef6898d4_base ::
     BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()

-- __unique:__ @instance FromFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())@
hs_bindgen_2da0a364ef6898d4 ::
     BG.FunPtr (Webview_t -> BG.Ptr BG.Void -> IO ())
  -> Webview_t -> BG.Ptr BG.Void -> IO ()
hs_bindgen_2da0a364ef6898d4 =
  \funPtr0 ->
    \x1 ->
      \x2 ->
        hs_bindgen_2da0a364ef6898d4_base (BG.castFunPtr funPtr0) (BG.toFFIType x1) (BG.toFFIType x2)

instance BG.ToFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ()) where

  toFunPtr = hs_bindgen_8bc34089d2b6c8f0

instance BG.FromFunPtr (Webview_t -> BG.Ptr BG.Void -> IO ()) where

  fromFunPtr = hs_bindgen_2da0a364ef6898d4
