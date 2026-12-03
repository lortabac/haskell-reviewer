{-# LANGUAGE TypeFamilies #-}
module A where
data family D a
data instance D Int = DI Int | DJ
