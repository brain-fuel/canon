{-# LANGUAGE BangPatterns #-}
-- | The matcher's view of the files of one side of a change, as questions about a tree. A forest is
-- every file of a revision under one root; a node is asked for its kind, its token, the unit it is, its
-- children, its parent, the unit that encloses it, its two hashes, and what lies under it. Nothing here
-- says how a forest is held: a caller never sees a position in an array, only a 'NodeId', which names a
-- node of the forest it was asked of and of no other, and a kind, a token or a unit name is an
-- identifier whose text is asked of the forest. 'fromRaws' is the one way in, so a builder that reads
-- another source can stand behind it. ref:DEC-matcher-forest
--
-- Layout. The two sides of a change are built together, so that a kind, a token and a unit name are one
-- number on both sides and two of them are equal when their numbers are. A node is a row of unboxed
-- columns, 8 bytes and four bits: its kind and its parent (4 each), and one bit each for whether the token
-- is a name, whether the node is a unit and whether it is a branch. A leaf has, besides, its token (4), in a
-- column of the leaves' tokens, since a branch's token is empty; it has no more than that, since its size is
-- one, its height one, and its hashes are those of its kind's and its token's
-- text, which the table of texts holds; a branch has a row of 24 bytes in columns of its own, the two
-- hashes (8 each), the number of nodes under it and its height (4 each). What a node has only sometimes,
-- or can be found from the rest, is not a column of its own: the file a node is in is found among the file's first nodes, the row of a
-- unit in the table of units is the count of unit bits before it, and the unit that encloses a node is
-- found among the units by their places and the units above each. What only a unit has, its kind, its
-- name, the tag a caller gave it and the unit above it, is a row of a table of units beside them (16
-- bytes a unit). A node's number is its place in pre-order, so its children are the nodes that follow
-- it, each next one after the last number inside the one before. ref:DEC-data-oriented-tree
module Canon.Match.Forest
  ( Forest
  , NodeId
  , Kind
  , Token
  , UnitName
  , Piece
  , pieceOfRaw
  , pieceSize
  , pieceUnits
  , Unchanged (..)
  , unchangedOf
  , retagPiece
  , untagPiece
  , fromRaws
  , fromPieces
  , sameTable
  , root
  , nodes
  , nodesBackwards
  , size
  , bytesPerNode
  , forDerivation
  , kind
  , kindText
  , token
  , tokenText
  , tokenKey
  , kindKey
  , unitNameKey
  , filePaths
  , fileNumber
  , tokensWhere
  , emptyToken
  , leafKey
  , isName
  , unit
  , isUnit
  , unitKindText
  , unitNameText
  , plainUnitName
  , units
  , tag
  , semanticHash
  , shapeHash
  , subtreeSize
  , lastInside
  , height
  , parent
  , children
  , descendants
  , foldDescendantsM
  , ancestors
  , enclosingUnit
  , fileOf
  , isLeaf
  , foldPostOrder
  ) where

import Canon.Match.Loop (forRange_, foldRange)
import Canon.Match.NodeId (NodeId (..), slot)
import Canon.Match.Tree (Address (..), Raw (..), hashText, mix, plainName, rawAddress, rawSize, shapeOf, tagBranch, tagLeaf, tagUnit, wordsOf)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import System.Mem (performMajorGC)
import Data.Bits (bit, popCount, setBit, shiftL, shiftR, testBit, (.&.), (.|.))
import Control.Monad.ST (ST, runST)
import Data.Int (Int32)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64, Word8)

-- | What sort of node it is, as a grammar names its rules. Two kinds of forests built together are
-- equal when their names are.
newtype Kind = Kind Word32
  deriving (Eq, Ord, Show)

-- | The text of a token, empty for a branch. Two tokens are equal when their text is.
newtype Token = Token Word32
  deriving (Eq, Ord, Show)

-- | The name a unit calls itself by, as it was written. Two names are equal when their text is.
newtype UnitName = UnitName Word32
  deriving (Eq, Ord, Show)

-- The texts of every kind, token and unit name of the two sides of a change, each once, and a hash of
-- them all that tells whether two forests were built together.
data Table = Table
  { tableTexts :: !(V.Vector Text)
  , tableHashes :: !(UV.Vector Word64)
  , tableStamp :: !Word64
  }

-- | The forest of a side's files. The columns are described in the module's header.
data Forest = Forest
  { fTable :: !Table
  , fKinds :: !(UV.Vector Word32)
  , fTokens :: !(UV.Vector Word32)
  , fNamed :: !(UV.Vector Word64)
  , fUnitBits :: !(UV.Vector Word64)
  , fUnitRanks :: !(UV.Vector Word32)
  , fBranchBits :: !(UV.Vector Word64)
  , fBranchRanks :: !(UV.Vector Word32)
  , fSems :: !(UV.Vector Word64)
  , fShapes :: !(UV.Vector Word64)
  , fSizes :: !(UV.Vector Word32)
  , fHeights :: !(UV.Vector Word32)
  , fParents :: !(UV.Vector Word32)
  , fFileStarts :: !(UV.Vector Word32)
  , fUnitKinds :: !(UV.Vector Word32)
  , fUnitNames :: !(UV.Vector Word32)
  , fUnitTags :: !(UV.Vector Int32)
  , fUnitNodes :: !(UV.Vector Word32)
  , fUnitUps :: !(UV.Vector Word32)
  , fPaths :: !(V.Vector FilePath)
  }

-- The number that stands for no parent, no unit and no row.
none :: Word32
none = maxBound

-- | The bytes a node costs in its columns, a branch's twenty-four more, the bits, the table of units and the
-- shared texts apart.
bytesPerNode :: Int
bytesPerNode = 4 + 4 + 4

-- | The forest without what only the passes that map nodes ask of it, the shape hash and the height of each
-- branch, twelve bytes for each, which the derivation of units never asks. A caller that holds nothing else of
-- the forest lets them go. 'shapeHash' and 'height' of the result are not to be asked. ref:DEC-data-oriented-tree
forDerivation :: Forest -> Forest
forDerivation f = f {fShapes = UV.empty, fHeights = UV.empty}

-- | Whether two forests were built together by 'fromRaws', which is when their kinds, tokens and
-- unit names can be compared.
sameTable :: Forest -> Forest -> Bool
sameTable a b = tableStamp (fTable a) == tableStamp (fTable b) && V.length (tableTexts (fTable a)) == V.length (tableTexts (fTable b))

-- | One file's rows, built as its tree is read, so that the raw tree is dropped at once and a commit
-- never holds the trees of its files beside their forests. The columns are those of a 'Forest' with
-- the file's nodes numbered from zero in pre-order, a table of the texts of its own, and a row for
-- each unit with the tag a caller gave it and its address, and the two hashes of the branches only, in
-- pre-order, a leaf's being those of its kind and its token; 'fromPieces' puts the pieces of a side
-- under one root in path order and shares one table of texts between the two sides, which is the
-- only place a node gets its number in a forest. ref:DEC-matcher-forest
data Piece = Piece
  { pTexts :: !(V.Vector Text)
  , pKinds :: !(UV.Vector Word32)
  , pTokens :: !(UV.Vector Word32)
  , pFlags :: !(UV.Vector Word8)
  , pSems :: !(UV.Vector Word64)
  , pShapes :: !(UV.Vector Word64)
  , pSizes :: !(UV.Vector Word32)
  , pUnitKinds :: !(UV.Vector Word32)
  , pUnitNames :: !(UV.Vector Word32)
  , pUnitTags :: !(UV.Vector Int32)
  , pUnitNodes :: !(UV.Vector Word32)
  , pUnitAddrs :: !(V.Vector Address)
  }
  deriving (Eq, Show)

-- | How many nodes a piece holds.
pieceSize :: Piece -> Int
pieceSize = UV.length . pKinds

-- | The units of a piece in pre-order: the tag a caller gave each, its kind, its name and its address.
pieceUnits :: Piece -> [(Int, Text, Text, Address)]
pieceUnits p =
  [ (fromIntegral (pUnitTags p UV.! i), pTexts p V.! toInt (pUnitKinds p UV.! i), pTexts p V.! toInt (pUnitNames p UV.! i), pUnitAddrs p V.! i)
  | i <- [0 .. UV.length (pUnitKinds p) - 1]
  ]

-- | What is kept of a file whose two sides have the same piece, so that neither piece is: the kind and name of each of its
-- units in pre-order, which is what a caller tags its own units by, and the kind and the matcher's hash of each unit, which
-- is what another file's unit has to equal to be a copy of one of them. Sixteen bytes and two texts a unit, and none a node.
-- ref:DEC-memory-target
data Unchanged = Unchanged
  { unchangedRows :: [(Text, Text)]
  , unchangedKeys :: [(Text, Word64)]
  }
  deriving (Eq, Show)

-- | The units of a piece, as 'Unchanged' keeps them. The hash of a unit is its node's semantic hash, which is the row of
-- the branches' hashes at the number of branches before it, or the mix of its kind and token for a unit that is a leaf.
unchangedOf :: Piece -> Unchanged
unchangedOf p = Unchanged rows keys
  where
    count = UV.length (pUnitKinds p)
    kindAt i = pTexts p V.! toInt (pUnitKinds p UV.! i)
    nameAt i = pTexts p V.! toInt (pUnitNames p UV.! i)
    rows = [(kindAt i, nameAt i) | i <- [0 .. count - 1]]
    branchesBefore = UV.prescanl' (+) (0 :: Word32) (UV.map (\z -> if z > 1 then 1 else 0) (pSizes p))
    hashAt i =
      let n = toInt (pUnitNodes p UV.! i)
       in if pSizes p UV.! n > 1
            then pSems p UV.! toInt (branchesBefore UV.! n)
            else mix (mix (mix tagLeaf (hashText (pTexts p V.! toInt (pKinds p UV.! n)))) (hashText (pTexts p V.! toInt (pTokens p UV.! n)))) tagUnit
    keys = [(kindAt i, hashAt i) | i <- [0 .. count - 1]]

-- | The piece with the tags of its units replaced, one for each unit in pre-order.
retagPiece :: [Int] -> Piece -> Piece
retagPiece tags p = p {pUnitTags = UV.fromListN (UV.length (pUnitTags p)) (map fromIntegral tags)}

-- | The piece with no unit tagged.
untagPiece :: Piece -> Piece
untagPiece p = p {pUnitTags = UV.map (const (-1)) (pUnitTags p)}

-- | The forests of an old side's files and a new side's, in path order under one root each, so that
-- a match can cross files and the order the files were given in changes nothing. They share one
-- table of kinds, tokens and unit names. The hashes of every node are the hashes of the tree of
-- hashes that the raw tree makes, which a test compares node for node. ref:DEC-parser-memory
fromRaws :: [(FilePath, Raw)] -> [(FilePath, Raw)] -> (Forest, Forest)
fromRaws olds news = fromPieces [(path, pieceOfRaw False raw) | (path, raw) <- olds] [(path, pieceOfRaw False raw) | (path, raw) <- news]

-- The number of a text in a table, giving it the next number when it is new. The text is copied, so
-- that the table does not keep alive the source a slice of it was read from.
intern :: STRef s (Map.Map Text Word32) -> Text -> ST s Word32
intern table t = do
  known <- readSTRef table
  case Map.lookup t known of
    Just i -> pure i
    Nothing -> do
      let i = fromIntegral (Map.size known)
      modifySTRef' table (Map.insert (T.copy t) i)
      pure i

-- A unit's row, as it is gathered while the nodes are numbered.
data UnitRow = UnitRow !Word32 !Word32 !Int32 !Word32 !Address

-- What filling a node reports to its parent: its semantic and shape hashes and its size.
data R = R !Word64 !Word64 !Int

-- | The rows of one file's raw tree. Each text is numbered in the order the nodes first name it (a
-- node's kind, its token, then its unit's kind and name, in pre-order), so that putting pieces
-- together gives the numbers the whole forest would. A unit read from a green tree is addressed by
-- its semantic hash; one read from text has an address only when asked for, which costs a digest of
-- its text form for every unit.
pieceOfRaw :: Bool -> Raw -> Piece
pieceOfRaw withAddresses raw = runST $ do
  table <- newSTRef Map.empty
  kinds <- UMV.new total
  tokens <- UMV.new total
  flags <- UMV.new total
  sems <- UMV.new branchTotal
  shapes <- UMV.new branchTotal
  sizes <- UMV.new total
  branchCount <- newSTRef (0 :: Int)
  unitList <- newSTRef []
  unitCount <- newSTRef (0 :: Int)
  let counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf raw]
      put n k t named sz = do
        UMV.write kinds n k
        UMV.write tokens n t
        UMV.write flags n (if named then 1 else 0)
        UMV.write sizes n (fromIntegral (sz :: Int))
      fill n r = do
        let leaf = null (rawKids r)
        -- A branch's place among the branches is taken as the node is met, in pre-order.
        branchAt <- readSTRef branchCount
        when (not leaf) (writeSTRef branchCount (branchAt + 1))
        k <- intern table (rawKind r)
        t <- intern table (rawText r)
        case rawUnit r of
          Nothing -> pure ()
          Just (unitKind, unitName) -> do
            uk <- intern table unitKind
            un <- intern table unitName
            i <- readSTRef unitCount
            writeSTRef unitCount (i + 1)
            -- The address is evaluated and copied here, so that it holds nothing of the raw tree.
            let !address = case (T.null (rawAddr r), withAddresses) of
                  (False, _) -> let !a = T.copy (rawAddr r) in Semantic a
                  (True, True) -> case rawAddress r of
                    TextForm a -> let !a' = T.copy a in TextForm a'
                    Semantic a -> let !a' = T.copy a in Semantic a'
                  (True, False) -> TextForm T.empty
            modifySTRef' unitList (UnitRow uk un (fromIntegral (rawTag r)) (fromIntegral n) address :)
        let step (acc, m) kid = do
              R s _ sz <- fill m kid
              pure (s : acc, m + sz)
        (revSems, next) <- foldM step ([], n + 1) (rawKids r)
        let kidSems = reverse revSems
            sem
              | leaf = mix (mix tagLeaf (hashText (rawKind r))) (hashText (rawText r))
              | otherwise = foldl' mix (mix tagBranch (hashText (rawKind r))) kidSems
            semFinal = mix sem (maybe 0 (const tagUnit) (rawUnit r))
            shape = if leaf then sem else shapeOf counts r
            sz = next - n
        put n k t (rawWord r) sz
        when (not leaf) (UMV.write sems branchAt semFinal >> UMV.write shapes branchAt shape)
        pure (R semFinal shape sz)
  _ <- fill 0 raw
  collected <- reverse <$> readSTRef unitList
  count <- readSTRef unitCount
  final <- readSTRef table
  let !texts = V.fromListN (Map.size final) (map fst (sortOn snd (Map.toList final)))
      !unitKinds = UV.fromListN count [k | UnitRow k _ _ _ _ <- collected]
      !unitNames = UV.fromListN count [x | UnitRow _ x _ _ _ <- collected]
      !unitTags = UV.fromListN count [x | UnitRow _ _ x _ _ <- collected]
      !unitNodes = UV.fromListN count [x | UnitRow _ _ _ x _ <- collected]
      !unitAddrs = V.fromListN count [x | UnitRow _ _ _ _ x <- collected]
  pKinds' <- UV.unsafeFreeze kinds
  pTokens' <- UV.unsafeFreeze tokens
  pFlags' <- UV.unsafeFreeze flags
  pSems' <- UV.unsafeFreeze sems
  pShapes' <- UV.unsafeFreeze shapes
  pSizes' <- UV.unsafeFreeze sizes
  pure
    Piece
      { pTexts = texts
      , pKinds = pKinds'
      , pTokens = pTokens'
      , pFlags = pFlags'
      , pSems = pSems'
      , pShapes = pShapes'
      , pSizes = pSizes'
      , pUnitKinds = unitKinds
      , pUnitNames = unitNames
      , pUnitTags = unitTags
      , pUnitNodes = unitNodes
      , pUnitAddrs = unitAddrs
      }
  where
    total = rawSize raw
    branchTotal = countBranches raw
    countBranches r = if null (rawKids r) then 0 else 1 + sum (map countBranches (rawKids r)) :: Int

-- | The forests of an old side's pieces and a new side's, each in path order (pieces of one path in
-- the order given) under one root, sharing one table of texts. The numbers of the texts are those of
-- the first node that names them, the old side's files first.
fromPieces :: [(FilePath, Piece)] -> [(FilePath, Piece)] -> (Forest, Forest)
fromPieces olds news = runST $ do
  table <- newSTRef Map.empty
  _ <- intern table T.empty
  oldSide <- assemble table olds
  newSide <- assemble table news
  final <- readSTRef table
  let ordered = V.fromListN (Map.size final) (map fst (sortOn snd (Map.toList final)))
      !stamp = V.foldl' (\h t -> mix h (hashText t)) 0 ordered
      shared = Table ordered (UV.fromListN (V.length ordered) (map hashText (V.toList ordered))) stamp
      !oldForest = oldSide shared
      !newForest = newSide shared
  pure (oldForest, newForest)

-- One side's columns, copied from its pieces and frozen, waiting for the table that the two sides
-- share. Each piece is read once, in order, and what it gives is a chunk of each column, so that nothing
-- the side has made is larger than a file, and a piece that has been copied is garbage while the next is
-- copied; the chunks of a column are joined when every piece is done, one column at a time, each column's
-- chunks gone as it is joined. The side never holds its pieces beside whole columns, nor all its columns
-- twice. ref:DEC-data-oriented-tree
assemble :: STRef s (Map.Map Text Word32) -> [(FilePath, Piece)] -> ST s (Table -> Forest)
assemble table files = do
  let sorted = sortOn fst files
      -- The paths are made whole before any piece is copied, so that nothing still to be computed holds the
      -- list of pieces the side is made from.
      !paths = let ps = map fst sorted in foldr seq () ps `seq` V.fromList ps
  acc <- consume (Acc 1 0 0 [] [] [] [] [] [] [] [] [] [] [] []) sorted
  rootKind <- intern table (T.pack "forest")
  _ <- intern table T.empty
  let !total = accBase acc
      !tallest = accTallest acc
      words64 = (total + 63) `div` 64
      !kinds = UV.concat (UV.singleton rootKind : reverse (accKinds acc))
  tokens <- pure $! UV.concat (reverse (accTokens acc))
  parents <- pure $! UV.concat (UV.singleton none : reverse (accParents acc))
  let !sems = UV.concat (UV.singleton 0 : reverse (accSems acc))
      !shapes = UV.concat (UV.singleton 0 : reverse (accShapes acc))
      !sizes = UV.concat (UV.singleton (fromIntegral total) : reverse (accSizes acc))
      !heights = UV.concat (UV.singleton (1 + tallest) : reverse (accHeights acc))
      !unitUps = UV.concat (reverse (accUps acc))
      rows = reverse (accRows acc)
      !unitKinds = UV.concat [k | Rows k _ _ _ <- rows]
      !unitNames = UV.concat [x | Rows _ x _ _ <- rows]
      !unitTags = UV.concat [x | Rows _ _ x _ <- rows]
      !unitNodes = UV.concat [x | Rows _ _ _ x <- rows]
      !named = bitsOf words64 (reverse (accNamed acc))
      !branchBits = bitsOf words64 (UV.singleton 0 : reverse (accBranchNodes acc))
      !unitBits = bitsOf words64 [unitNodes]
      !branchRanks = UV.map fromIntegral (UV.prescanl' (+) (0 :: Int) (UV.map popCount branchBits))
      !unitRanks = UV.map fromIntegral (UV.prescanl' (+) (0 :: Int) (UV.map popCount unitBits))
      !fileStarts = UV.fromListN (V.length paths) (reverse (accStarts acc))
  pure $ \shared ->
    Forest
      { fTable = shared
      , fKinds = kinds
      , fTokens = tokens
      , fNamed = named
      , fUnitBits = unitBits
      , fUnitRanks = unitRanks
      , fBranchBits = branchBits
      , fBranchRanks = branchRanks
      , fSems = sems
      , fShapes = shapes
      , fSizes = sizes
      , fHeights = heights
      , fParents = parents
      , fFileStarts = fileStarts
      , fUnitKinds = unitKinds
      , fUnitNames = unitNames
      , fUnitTags = unitTags
      , fUnitNodes = unitNodes
      , fUnitUps = unitUps
      , fPaths = paths
      }
  where
    consume !acc remaining = case remaining of
      [] -> pure acc
      (item : rest) -> copy acc item >>= \acc' -> consume acc' rest
    copy (Acc !base !unitBase !tallestSoFar kindsL tokensL parentsL semsL shapesL sizesL heightsL upsL rowsL namedL branchL startsL) (_, piece) = do
      remap <- UV.fromListN (V.length (pTexts piece)) <$> mapM (intern table) (V.toList (pTexts piece))
      let n = pieceSize piece
          branches = UV.foldl' (\c z -> if z > 1 then c + 1 else c) 0 (pSizes piece)
          namedCount = UV.foldl' (\c z -> if z == 1 then c + 1 else c) 0 (pFlags piece)
          unitCount = UV.length (pUnitKinds piece)
      -- The pieces already copied are garbage, and their arrays are large objects that only a major
      -- collection frees, so one is asked for as often as a million nodes have been copied.
      when ((base + n) `div` 1000000 /= base `div` 1000000) (unsafeIOToST performMajorGC)
      -- What the piece does not hold, it is derived from the sizes: a node's parent is the nearest
      -- node before it whose subtree reaches it, its height one more than its tallest child's, and the
      -- unit it stands in the nearest unit it is or has above it.
      local <- UMV.new n
      high <- UMV.replicate n (1 :: Word32)
      unitAt <- UMV.replicate n none
      near <- UMV.new n
      kinds <- UMV.new n
      tokens <- UMV.new (n - branches)
      parents <- UMV.new n
      sems <- UMV.new branches
      shapes <- UMV.new branches
      sizes <- UMV.new branches
      heights <- UMV.new branches
      ups <- UMV.new unitCount
      namedNodes <- UMV.new namedCount
      branchNodes <- UMV.new branches
      forM_ (zip [0 ..] (UV.toList (pUnitNodes piece))) $ \(row, node) -> UMV.write unitAt (toInt node) (row :: Word32)
      let climb stack i = case stack of
            ((_, end) : more) | end <= i -> climb more i
            _ -> stack
          walk _ i | i >= n = pure ()
          walk stack i = do
            let stack' = climb stack i
                size' = UV.unsafeIndex (pSizes piece) i
            UMV.write local i (case stack' of ((top, _) : _) -> top; [] -> none)
            walk ((fromIntegral i, i + toInt size') : stack') (i + 1)
      walk [] 0
      forRange_ 1 n $ \k -> do
        let i = n - k
        p <- UMV.read local i
        h <- UMV.read high i
        q <- UMV.read high (toInt p)
        when (h + 1 > q) (UMV.write high (toInt p) (h + 1))
      (_, _, _) <-
        foldRange 0 n (0 :: Int, 0 :: Int, 0 :: Int) $ \(!bi, !ni, !li) i -> do
          let at' column = UV.unsafeIndex column i
          parentOf <- UMV.read local i
          row <- UMV.read unitAt i
          above <- if parentOf == none then pure none else UMV.read near (toInt parentOf)
          UMV.write near i (if row /= none then row + fromIntegral unitBase else above)
          when (row /= none) (UMV.write ups (toInt row) above)
          UMV.write kinds i (UV.unsafeIndex remap (toInt (at' (pKinds piece))))
          UMV.write parents i (if parentOf == none then 0 else parentOf + fromIntegral base)
          ni' <-
            if at' (pFlags piece) == 1
              then UMV.write namedNodes ni (fromIntegral (base + i)) >> pure (ni + 1)
              else pure ni
          if at' (pSizes piece) > 1
            then do
              height' <- UMV.read high i
              UMV.write sems bi (UV.unsafeIndex (pSems piece) bi)
              UMV.write shapes bi (UV.unsafeIndex (pShapes piece) bi)
              UMV.write sizes bi (at' (pSizes piece))
              UMV.write heights bi height'
              UMV.write branchNodes bi (fromIntegral (base + i))
              pure (bi + 1, ni', li)
            else do
              -- Only a leaf has a token of its own, and the leaves' tokens are in the order of the leaves.
              UMV.write tokens li (UV.unsafeIndex remap (toInt (at' (pTokens piece))))
              pure (bi, ni', li + 1)
      top <- if n > 0 then UMV.read high 0 else pure 0
      kinds' <- UV.unsafeFreeze kinds
      tokens' <- UV.unsafeFreeze tokens
      parents' <- UV.unsafeFreeze parents
      sems' <- UV.unsafeFreeze sems
      shapes' <- UV.unsafeFreeze shapes
      sizes' <- UV.unsafeFreeze sizes
      heights' <- UV.unsafeFreeze heights
      ups' <- UV.unsafeFreeze ups
      named' <- UV.unsafeFreeze namedNodes
      branchNodes' <- UV.unsafeFreeze branchNodes
      -- The rows are evaluated here, not left as thunks that would hold the piece until the side is done.
      let !rowKinds = UV.map (UV.unsafeIndex remap . toInt) (pUnitKinds piece)
          !rowNames = UV.map (UV.unsafeIndex remap . toInt) (pUnitNames piece)
          !rowTags = UV.force (pUnitTags piece)
          !rowNodes = UV.map (+ fromIntegral base) (pUnitNodes piece)
          !rows = Rows rowKinds rowNames rowTags rowNodes
      pure
        Acc
          { accBase = base + n
          , accUnitBase = unitBase + unitCount
          , accTallest = max tallestSoFar top
          , accKinds = kinds' : kindsL
          , accTokens = tokens' : tokensL
          , accParents = parents' : parentsL
          , accSems = sems' : semsL
          , accShapes = shapes' : shapesL
          , accSizes = sizes' : sizesL
          , accHeights = heights' : heightsL
          , accUps = ups' : upsL
          , accRows = rows : rowsL
          , accNamed = named' : namedL
          , accBranchNodes = branchNodes' : branchL
          , accStarts = fromIntegral base : startsL
          }
-- What an assembling side has so far: where the next piece's nodes and units start, the tallest piece, and
-- the chunks every piece has given, last piece first.
data Acc = Acc
  { accBase :: !Int
  , accUnitBase :: !Int
  , accTallest :: !Word32
  , accKinds :: ![UV.Vector Word32]
  , accTokens :: ![UV.Vector Word32]
  , accParents :: ![UV.Vector Word32]
  , accSems :: ![UV.Vector Word64]
  , accShapes :: ![UV.Vector Word64]
  , accSizes :: ![UV.Vector Word32]
  , accHeights :: ![UV.Vector Word32]
  , accUps :: ![UV.Vector Word32]
  , accRows :: ![Rows]
  , accNamed :: ![UV.Vector Word32]
  , accBranchNodes :: ![UV.Vector Word32]
  , accStarts :: ![Word32]
  }

-- A bit for each of the nodes the columns name, in as many words as there are nodes to number.
bitsOf :: Int -> [UV.Vector Word32] -> UV.Vector Word64
bitsOf words64 nodeColumns = runST $ do
  bits <- UMV.replicate words64 (0 :: Word64)
  forM_ nodeColumns $ \column -> forRange_ 0 (UV.length column) $ \k -> do
    let i = toInt (UV.unsafeIndex column k)
    UMV.unsafeModify bits (`setBit` (i .&. 63)) (i `shiftR` 6)
  UV.unsafeFreeze bits

-- A piece's rows of the table of units, once it has been copied: kinds, names, tags and nodes.
data Rows = Rows !(UV.Vector Word32) !(UV.Vector Word32) !(UV.Vector Int32) !(UV.Vector Word32)

-- The last place in a column that is not larger than a number, the column being in order, or minus one
-- when there is none.
lastAtMost :: UV.Vector Word32 -> Word32 -> Int
lastAtMost column x = go 0 (UV.length column)
  where
    go lo hi
      | lo >= hi = lo - 1
      | UV.unsafeIndex column mid <= x = go (mid + 1) hi
      | otherwise = go lo mid
      where
        mid = (lo + hi) `div` 2

bitAt :: UV.Vector Word64 -> Int -> Bool
bitAt column i = testBit (column UV.! (i `shiftR` 6)) (i .&. 63)

-- The row of a branch among the branches, if the node is one.
branchRow :: Forest -> NodeId -> Maybe Int
branchRow f n
  | bitAt (fBranchBits f) i = Just (toInt (fBranchRanks f UV.! w) + popCount ((fBranchBits f UV.! w) .&. (bit (i .&. 63) - 1)))
  | otherwise = Nothing
  where
    i = slot n
    w = i `shiftR` 6

-- The key of the token of a node. Only a leaf has one of its own, so the column of tokens holds the leaves' in
-- order, and a leaf's place in it is the node's place less the branches before it; a branch's token is the
-- empty text, which is the first of the table. ref:DEC-data-oriented-tree
tokenAt :: Forest -> NodeId -> Word32
tokenAt f n
  | testBit word (i .&. 63) = 0
  | otherwise = UV.unsafeIndex (fTokens f) (i - toInt (fBranchRanks f UV.! w) - popCount (word .&. (bit (i .&. 63) - 1)))
  where
    i = slot n
    w = i `shiftR` 6
    word = fBranchBits f UV.! w

-- The hash of a leaf's kind and token, which is its shape and, with what a unit adds, its semantic
-- hash: the same mix of the two texts' hashes as the raw tree made.
leafHash :: Forest -> NodeId -> Word64
leafHash f n = mix (mix tagLeaf (UV.unsafeIndex hashes (toInt (at (fKinds f) n)))) (UV.unsafeIndex hashes (toInt (tokenAt f n)))
  where
    hashes = tableHashes (fTable f)

-- | The node above every file.
root :: NodeId
root = NodeId 0

-- | Every node, each before the nodes under it.
nodes :: Forest -> [NodeId]
nodes f = map NodeId [0 .. size f - 1]

-- | Every node but the root, the last first, read as it is asked for and never held whole.
nodesBackwards :: Forest -> [NodeId]
nodesBackwards f = map NodeId [size f - 1, size f - 2 .. 1]

-- | How many nodes the forest has.
size :: Forest -> Int
size = UV.length . fKinds

at :: UV.Unbox a => UV.Vector a -> NodeId -> a
at column n = column UV.! slot n

toInt :: Word32 -> Int
toInt = fromIntegral

optional :: Word32 -> Maybe NodeId
optional w = if w == none then Nothing else Just (NodeId (toInt w))

text :: Forest -> Word32 -> Text
text f i = tableTexts (fTable f) V.! toInt i

-- | The kind of a node.
kind :: Forest -> NodeId -> Kind
kind f = Kind . at (fKinds f)

-- | The name of a kind.
kindText :: Forest -> Kind -> Text
kindText f (Kind i) = text f i

-- | The token a node is, empty for a branch.
token :: Forest -> NodeId -> Token
token f = Token . tokenAt f

-- | The text of a token.
tokenText :: Forest -> Token -> Text
tokenText f (Token i) = text f i

-- | A number that is the same for two tokens of forests built together exactly when their text is, for a
-- column of tokens that needs no more. ref:DEC-data-oriented-tree
tokenKey :: Token -> Word32
tokenKey (Token i) = i

-- | The same for kinds.
kindKey :: Kind -> Word32
kindKey (Kind i) = i

-- | The same for unit names.
unitNameKey :: UnitName -> Word32
unitNameKey (UnitName i) = i

-- | The paths of the files of the forest, in order.
filePaths :: Forest -> [FilePath]
filePaths = V.toList . fPaths

-- | The place of the file a node is in among 'filePaths', minus one for the root, which is in none.
fileNumber :: Forest -> NodeId -> Int
fileNumber f n
  | slot n == 0 = -1
  | otherwise = lastAtMost (fFileStarts f) (fromIntegral (slot n))

-- | The tokens, among every text the table of the forest holds, whose text a test accepts, each with its
-- text, in the order of their keys. A text is one number in a table whatever it names, so this finds the
-- token of a name that is given as text without a map of every text. ref:DEC-matcher-forest
tokensWhere :: Forest -> (Text -> Bool) -> [(Token, Text)]
tokensWhere f accept = [(Token (fromIntegral i), t) | (i, t) <- zip [0 :: Int ..] (V.toList (tableTexts (fTable f))), accept t]

-- | The token of no text, which every branch has.
emptyToken :: Token
emptyToken = Token 0

-- | A number that is the same for two nodes of forests built together exactly when their kinds and
-- their tokens are the same, for an index that needs a key and no more.
leafKey :: Forest -> NodeId -> Word64
leafKey f n = (fromIntegral (at (fKinds f) n) `shiftL` 32) .|. fromIntegral (tokenAt f n)

-- | Whether a node is a token that is a name a program may rename.
isName :: Forest -> NodeId -> Bool
isName f n = bitAt (fNamed f) (slot n)

-- The row of a node in the table of units, if it is a unit.
unitRow :: Forest -> NodeId -> Maybe Int
unitRow f n
  | bitAt (fUnitBits f) i = Just (toInt (fUnitRanks f UV.! w) + popCount ((fUnitBits f UV.! w) .&. (bit (i .&. 63) - 1)))
  | otherwise = Nothing
  where
    i = slot n
    w = i `shiftR` 6

-- | The unit a node is, with its kind and its name, if it is one.
unit :: Forest -> NodeId -> Maybe (Kind, UnitName)
unit f n = case unitRow f n of
  Nothing -> Nothing
  Just r -> let !k = Kind (fUnitKinds f UV.! r)
                !name = UnitName (fUnitNames f UV.! r)
             in Just (k, name)

-- | Whether a node is a unit.
isUnit :: Forest -> NodeId -> Bool
isUnit f n = bitAt (fUnitBits f) (slot n)

-- | The kind of the unit a node is, as the grammar labels it, empty for a node that is not one.
unitKindText :: Forest -> NodeId -> Text
unitKindText f n = maybe T.empty (kindText f . fst) (unit f n)

-- | The name of a unit.
unitNameText :: Forest -> UnitName -> Text
unitNameText f (UnitName i) = text f i

-- | The name a unit calls itself by as one identifier, with a qualifier, a slash arity and an ordinal
-- dropped, empty for a node that is not a unit or whose name is not one identifier.
plainUnitName :: Forest -> NodeId -> Text
plainUnitName f n = maybe T.empty (plainName . unitNameText f . snd) (unit f n)

-- | Every unit of the forest, in pre-order.
units :: Forest -> [NodeId]
units f = map (NodeId . toInt) (UV.toList (fUnitNodes f))

-- | The number a caller gave the unit when it built the forest, or minus one.
tag :: Forest -> NodeId -> Int
tag f n = maybe (-1) (\r -> fromIntegral (fUnitTags f UV.! r)) (unitRow f n)

-- | A hash of what a node is, which a rename of a unit's own name and a reformat leave alone.
semanticHash :: Forest -> NodeId -> Word64
semanticHash f n = case branchRow f n of
  Just r -> fSems f UV.! r
  Nothing -> mix (leafHash f n) (if isUnit f n then tagUnit else 0)

-- | A hash of the shape of a node, which also a renaming of every name that occurs only inside it leaves alone.
shapeHash :: Forest -> NodeId -> Word64
shapeHash f n = case branchRow f n of
  Just r -> fShapes f UV.! r
  Nothing -> leafHash f n

-- | How many nodes a node holds, itself included.
subtreeSize :: Forest -> NodeId -> Int
subtreeSize f n = maybe 1 (\r -> toInt (fSizes f UV.! r)) (branchRow f n)

-- | The last node inside a node, which is the node itself for a leaf.
lastInside :: Forest -> NodeId -> NodeId
lastInside f n = NodeId (slot n + subtreeSize f n - 1)

-- | The longest way down from a node, counting the node.
height :: Forest -> NodeId -> Int
height f n = maybe 1 (\r -> toInt (fHeights f UV.! r)) (branchRow f n)

-- | The node a node is a child of, none for the root.
parent :: Forest -> NodeId -> Maybe NodeId
parent f n = optional (at (fParents f) n)

-- | The children of a node, in order.
children :: Forest -> NodeId -> [NodeId]
children f n = go (slot n + 1)
  where
    end = slot (lastInside f n)
    go i
      | i > end = []
      | otherwise = NodeId i : go (slot (lastInside f (NodeId i)) + 1)

-- | Every node strictly under a node, each before the nodes under it.
descendants :: Forest -> NodeId -> [NodeId]
descendants f n = map NodeId [slot n + 1 .. slot (lastInside f n)]

-- | Folds the nodes strictly under a node, each before the nodes under it, in a monad, one at a time: no
-- list of them is made, which for the container of a whole file is millions of nodes.
foldDescendantsM :: Monad m => (a -> NodeId -> m a) -> a -> Forest -> NodeId -> m a
foldDescendantsM step start f n = go (slot n + 1) start
  where
    end = slot (lastInside f n)
    go !i !acc
      | i > end = pure acc
      | otherwise = step acc (NodeId i) >>= go (i + 1)

-- | The nodes above a node, nearest first.
ancestors :: Forest -> NodeId -> [NodeId]
ancestors f n = case parent f n of
  Nothing -> []
  Just p -> p : ancestors f p

-- | The unit a node stands in, the node itself if it is one, none outside every unit.
enclosingUnit :: Forest -> NodeId -> Maybe NodeId
enclosingUnit f n = go (lastAtMost (fUnitNodes f) (fromIntegral (slot n)))
  where
    go row
      | row < 0 = Nothing
      | slot n <= slot (lastInside f (NodeId (toInt u))) = Just (NodeId (toInt u))
      | otherwise = go (up row)
      where
        u = fUnitNodes f UV.! row
        up r = let above = fUnitUps f UV.! r in if above == none then -1 else toInt above

-- | The path of the file a node is in, empty for the root.
fileOf :: Forest -> NodeId -> FilePath
fileOf f n
  | slot n == 0 = ""
  | otherwise = fPaths f V.! lastAtMost (fFileStarts f) (fromIntegral (slot n))

-- | Whether a node has no children.
isLeaf :: Forest -> NodeId -> Bool
isLeaf f n = subtreeSize f n == 1

-- | Folds a node and what lies under it, each node after the nodes under it, given the node and the
-- results for its children.
foldPostOrder :: Forest -> (NodeId -> [a] -> a) -> NodeId -> a
foldPostOrder f step n = step n [foldPostOrder f step c | c <- children f n]
