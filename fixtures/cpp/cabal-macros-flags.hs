-- cpp-flags: -DVERSION_base="9" -DVERSION_other_pkg="9" -DVERSION_my_pkg="9" -DCURRENT_PACKAGE_VERSION="9" -DTOOL_VERSION_ghc="9" -DVERSION_none="9" -UCURRENT_COMPONENT_ID -UVERSION_base
{-# LANGUAGE CPP #-}
-- The same package as cabal-macros.hs.
module CabalMacrosFlags where

-- Dependencies: ours win.
versionBase = VERSION_base
versionOther = VERSION_other_pkg

-- The rest: the flag wins.
versionSelf = VERSION_my_pkg
packageVersion = CURRENT_PACKAGE_VERSION
toolGhc = TOOL_VERSION_ghc
versionNone = VERSION_none

-- -U does nothing.
componentId = CURRENT_COMPONENT_ID
