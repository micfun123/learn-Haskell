main :: IO ()
main = do
  let p = 23
      g = 5
      a = 4
      b = 3

      bigA = g^a `mod` p
      bigB = g^b `mod` p

      s1 = bigB^a `mod` p 
      s2 = bigA^b `mod` p

  putStrLn "Alice's public key (bigA):"
  print bigA
  putStrLn "Bob's public key (bigB):"
  print bigB
  putStrLn "Alice's shared secret (s1):"
  print s1
  putStrLn "Bob's shared secret (s2):"
  print s2