-- #28276: case merging produced Core with shadowing, and the demand
-- analyser unleashed the free-variable demands of a join point onto a
-- shadowing case binder, so the outer binder was found absent
-- ("Entered absent arg").  See Note [Shadowing in the demand analyser].
module Main (main) where

data Kind = KZ | KT
          | A0 | B0 | A1 | B1 | A2 | B2 | A3 | B3
          | A4 | B4 | A5 | B5 | A6 | B6 | A7 | B7
  deriving (Show, Enum, Bounded)

{-# NOINLINE g #-}
g :: Int -> Int -> Int
g a b = a * 10 + b

{-# NOINLINE f #-}
f :: Kind -> Int -> Int -> Int
f k x y = case k of
  KT -> 0
  _ -> let v0 = g (fromEnum k) x
           j0 = case k of { KZ -> g v0 x; _ -> g v0 y } + v0 in
       case k of
         A0 -> x `seq` j0
         B0 -> y `seq` j0
         _ -> let v1 = g (fromEnum k) x
                  j1 = case k of { KZ -> g v1 x; _ -> g v1 y } + v1 in
              case k of
                A1 -> x `seq` j1
                B1 -> y `seq` j1
                _ -> let v2 = g (fromEnum k) x
                         j2 = case k of { KZ -> g v2 x; _ -> g v2 y } + v2 in
                     case k of
                       A2 -> x `seq` j2
                       B2 -> y `seq` j2
                       _ -> let v3 = g (fromEnum k) x
                                j3 = case k of { KZ -> g v3 x; _ -> g v3 y } + v3 in
                            case k of
                              A3 -> x `seq` j3
                              B3 -> y `seq` j3
                              _ -> let v4 = g (fromEnum k) x
                                       j4 = case k of { KZ -> g v4 x; _ -> g v4 y } + v4 in
                                   case k of
                                     A4 -> x `seq` j4
                                     B4 -> y `seq` j4
                                     _ -> let v5 = g (fromEnum k) x
                                              j5 = case k of { KZ -> g v5 x; _ -> g v5 y } + v5 in
                                          case k of
                                            A5 -> x `seq` j5
                                            B5 -> y `seq` j5
                                            _ -> let v6 = g (fromEnum k) x
                                                     j6 = case k of { KZ -> g v6 x; _ -> g v6 y } + v6 in
                                                 case k of
                                                   A6 -> x `seq` j6
                                                   B6 -> y `seq` j6
                                                   _ -> let v7 = g (fromEnum k) x
                                                            j7 = case k of { KZ -> g v7 x; _ -> g v7 y } + v7 in
                                                        case k of
                                                          A7 -> x `seq` j7
                                                          B7 -> y `seq` j7
                                                          _  -> g x y

main :: IO ()
main = mapM_ (\k -> print (k, f k 10 20)) [minBound ..]
