{-# LANGUAGE TypeFamilies #-}
module A where
data family D a
newtype instance D Int = DI Int
