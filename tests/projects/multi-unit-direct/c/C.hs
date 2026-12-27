{-# LANGUAGE TypeApplications #-}
module C where
import A

cFoo :: AType -> String
cFoo = myMethod @AType
