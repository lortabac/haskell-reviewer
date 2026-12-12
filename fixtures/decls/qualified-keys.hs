{-# LANGUAGE DataKinds, TypeFamilies, TypeOperators, StandaloneDeriving #-}
-- Instance keys keep the module of a qualified name (D-407).
module Q.Keys where

import qualified Data.OpenApi as S
import Data.Schema
import qualified Deriving.Swagger as D
import qualified Data.Aeson as D
import qualified Generics.SOP as GSOP
import GHC.Generics (Generic)
import qualified Fam as F
import Ops as O

data User = User
  deriving (Generic)

-- Two classes of one name: two keys.
instance S.ToSchema User

instance ToSchema User

-- The alias is shared by two imports: as written.
instance D.Thing User

-- A class from the alias, a deriving clause too.
instance GSOP.Generic User

data Other = Other
  deriving (GSOP.Generic, Generic)

-- This module's own name: bare.
instance Show Q.Keys.User

-- Unknown qualifier: as written.
instance Show X.Y

-- Qualified operators and ticks.
instance C (a O.:+: b)

instance C ((O.:+:) a)

instance a O.~~ b

instance C (P 'O.Z)

-- Families and their deriving clauses.
type instance F.Elem User = Int

data instance F.Key (S.Schema a) = Key
  deriving (Show)

deriving instance Eq (F.Key (S.Schema a))
