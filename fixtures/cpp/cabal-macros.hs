{-# LANGUAGE CPP #-}
-- my-pkg 1.2, sublibrary foo. It depends on base and on the local
-- other-pkg 0.3.
module CabalMacros where

-- A dependency we don't know the version of.
versionBase = VERSION_base
#ifdef VERSION_base
versionBaseDefined = MIN_VERSION_base(4,0,0)
#endif

-- A local dependency. - is _.
versionOther = VERSION_other_pkg
#ifdef VERSION_other_pkg
otherDefined = MIN_VERSION_other_pkg(9,9,9)
#endif

-- The package itself.
versionSelf = VERSION_my_pkg
#ifdef MIN_VERSION_my_pkg
selfDefined = MIN_VERSION_my_pkg(1,2,0)
#endif

-- Nobody's.
versionNone = VERSION_none
#ifndef VERSION_none
noneDefined = MIN_VERSION_none(1,0,0)
#endif

packageVersion = CURRENT_PACKAGE_VERSION
packageKey = CURRENT_PACKAGE_KEY
componentId = CURRENT_COMPONENT_ID
#if defined(CURRENT_PACKAGE_VERSION) && defined(CURRENT_PACKAGE_KEY) && \
    defined(CURRENT_COMPONENT_ID)
currentDefined = True
#endif

-- GHC's tools.
toolGhc = TOOL_VERSION_ghc
toolGhcPkg = TOOL_VERSION_ghc_pkg
toolRunghc = TOOL_VERSION_runghc
#ifndef TOOL_VERSION_ghc
#error no GHC
#endif
#if MIN_TOOL_VERSION_ghc(9,14,1)
ghcNewEnough = True
#endif
#if MIN_TOOL_VERSION_ghc_pkg(9,14,2)
ghcPkgNewEnough = True
#endif
#if defined(MIN_TOOL_VERSION_runghc)
runghcDefined = True
#endif

-- Another tool.
#ifdef TOOL_VERSION_alex
alex = TOOL_VERSION_alex
#endif
#if !defined(MIN_TOOL_VERSION_alex) && MIN_TOOL_VERSION_alex(9,9,9)
alexNewEnough = True
#endif
