--
-- Double-ended queues i.e. deques
--
module Deque where

import Test.QuickCheck

newtype Deque a = MkQ ([a], [a])
  deriving Show

empty :: Deque a
empty = MkQ ([], [])

isEmpty :: Deque a -> Bool
isEmpty (MkQ ([],[])) = True
isEmpty _             = False


-- push to the front and back;
-- these are worst-case O(1)
pushFront :: a -> Deque a -> Deque a
pushFront x (MkQ (fr,bk)) = MkQ (x:fr, bk)

pushBack :: a -> Deque a -> Deque a
pushBack x (MkQ (fr,bk)) = MkQ (fr, x:bk)

-- pop from the front or the back
popFront :: Deque a -> Deque a
popFront dq = extract (normalize dq)
  where
    extract (MkQ (x:fr, bk)) = MkQ (fr,bk)
    extract (MkQ ([],  [x])) = empty   -- special case for a single element
    extract _                = error "popFront: empty deque"

popBack :: Deque a -> Deque a
popBack dq = extract (normalize dq)
  where
    extract (MkQ (fr, x:bk)) = MkQ (fr, bk)
    extract _                = error "popBack: empty deque"

-- extract the front and back elements
front :: Deque a -> a
front dq = extract (normalize dq)
  where
    extract (MkQ (x:_,_))   = x
    extract (MkQ ([], [x])) = x
    extract _               = error "front: empty deque"

back :: Deque a -> a
back dq = extract (normalize dq)
  where
    extract (MkQ (_,x:_))   = x
    extract _               = error "brack: empty deque"


-- | normalize a deque
normalize :: Deque a -> Deque a
normalize (MkQ ([], back)) = MkQ (front', reverse back')
  -- front is empty
  where
    n = length back
    k = div n 2
    (front', back') = splitAt k (reverse back)
normalize (MkQ (front,[])) = MkQ (front', reverse back')
  -- back is empty
  where
    n = length front
    k = div n 2
    (front', back') = splitAt k front
-- all other cases: no change
normalize dq = dq



----------------------------------------------------
-- Testing amortized complexity bounds
----------------------------------------------------

instance Arbitrary a => Arbitrary (Deque a) where
  arbitrary = MkQ <$> arbitrary

  
-- cost functions
normalizeT :: Deque a -> Int
normalizeT (MkQ ([],  back))  = 1 + length back
normalizeT (MkQ (front, []))  = 1 + length front
normalizeT _                  = 1

popFrontT :: Deque a -> Int
popFrontT dq = 1 + normalizeT dq

popBackT :: Deque a -> Int
popBackT dq = 1 + normalizeT dq

-- potential function
phi :: Deque a -> Int
phi (MkQ (fr, bk)) = abs (length fr - length bk)


prop_InitialPotential :: Property
prop_InitialPotential
  = property (phi empty === 0)

prop_NonNegativePotencial  :: Deque Int -> Property
prop_NonNegativePotencial dq
  = property (phi dq >= 0)

prop_AmortizedPopFront :: Deque Int -> Property
prop_AmortizedPopFront dq
  = not (isEmpty dq) ==>
    popFrontT dq + phi (popFront dq) - phi dq <= 4

prop_AmortizedPopBack :: Deque Int -> Property
prop_AmortizedPopBack dq
  = not (isEmpty dq) ==>
    popBackT dq + phi (popBack dq) - phi dq <= 3


--- Template Haskell stuff to run all tests    
return []

runAllTests :: IO ()
runAllTests = $quickCheckAll >> return ()
