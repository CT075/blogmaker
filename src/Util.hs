module Util (module Util) where

import Control.Arrow
import Data.Functor.Identity
import Data.Maybe
import GHC.Generics

type family HKD f a where
  HKD Identity a = a
  HKD f a = f a

class GOverlay i o where
  goverlay :: i p -> o p -> o p

instance GOverlay (K1 a (Maybe k)) (K1 a k) where
  goverlay (K1 mk) (K1 k) = K1 (fromMaybe k mk)

instance (GOverlay i1 o1, GOverlay i2 o2) => GOverlay (i1 :*: i2) (o1 :*: o2) where
  goverlay (l1 :*: r1) (l2 :*: r2) = goverlay l1 l2 :*: goverlay r1 r2

instance (GOverlay i o) => GOverlay (M1 _a _b i) (M1 _a' _b' o) where
  goverlay (M1 x) (M1 y) = M1 (goverlay x y)

instance GOverlay V1 V1 where
  goverlay = undefined

instance GOverlay U1 U1 where
  goverlay = const id

overlay
  :: ( Generic (f Maybe)
     , Generic (f Identity)
     , GOverlay (Rep (f Maybe)) (Rep (f Identity))
     )
  => f Maybe
  -> f Identity
  -> f Identity
-- overlay opts defaults = to $ goverlay (from opts) (from defaults)
overlay = curry $ to . uncurry goverlay . (from *** from)

(>.>) :: (a -> b) -> (b -> c) -> (a -> c)
(>.>) = flip (.)
