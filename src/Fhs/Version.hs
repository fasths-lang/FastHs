module Fhs.Version (fastHsVersion, versionRequested) where

fastHsVersion :: Str
fastHsVersion = "0.5.0-rc.1"

versionRequested :: [Str] -> Bool
versionRequested [arg] = strEq arg "--version" || strEq arg "-V"
versionRequested _ = False
