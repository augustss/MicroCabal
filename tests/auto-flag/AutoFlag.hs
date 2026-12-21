{-# LANGUAGE CPP #-}
module AutoFlag(hasDep) where
#if HAS_DEP
import NoSuchModule
#endif

hasDep :: Bool
#if HAS_DEP
hasDep = True
#else
hasDep = False
#endif
