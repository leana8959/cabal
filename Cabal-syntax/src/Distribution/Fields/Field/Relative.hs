{-# LANGUAGE OverloadedStrings #-}

-- | We define an alternative algebra on Fields with relative positioning.
--   This will help the modification, abstracting away the positing shifting.
--
--   The Offset represents the row,column offset to the previous AST element.
module Distribution.Fields.Field.Relative where

import Control.Monad.State (State, StateT, get, gets, modify, runState, put)
import Distribution.Fields.Field
import Distribution.Parsec.Position

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Functor.Identity
import Data.Kind
import Distribution.Compat.Lens (Lens')

-- TODO(leana8959): do the aliases properly

type EpField = FieldConcrete Position (WithComments Position)
type RelEpField = FieldConcrete RelRowPos (WithComments RelRowPos)

type EpFieldLine = FieldLine (WithComments Position)
type RelEpFieldLine = FieldLine (WithComments RelRowPos)

type EpSecArg = SectionArg (WithComments Position)
type RelEpSecArg = SectionArg (WithComments RelRowPos)

type PosM = State Position

-- TODO(leana8959):
-- To generate a relative field.
-- It can be useful to have a current column and current indent where:
-- - current indent represents the indentation of the field
-- - current column is incremented and reset (reset to current indent) at linebreak.
--
-- We consider two other operations, indent and dedent which modifies the current indentation and current column.
--
-- Future work:
-- - Enhance this with a configuration option that specifies what identation size are we considering.
--
-- - Questions:
--   - Is it relevant to have a counter that counts the distance to the previous element?
--
-- - Abstractions:
--   - We noticed that there are "always-a-line" elements (comments, fieldlines) and "within-a-line" elements (field name, section name, section args)
--     Maybe it can be useful to create an abstraction and regroup these two concepts.
data GenRelFieldState = GenRFS
  { genRFSCurColumn :: !Int
  , genRFSCurIndent :: !Int
  }
type ColM = State GenRelFieldState

-- | Position where the line is relative
data RelRowPos = RelRowPos
  {-# UNPACK #-} !Int -- row offset
  {-# UNPACK #-} !Int -- column position
  deriving (Eq, Ord, Show, Read)

-- Conversion to Relative Fields.

relRowFields :: [EpField] -> PosM [RelEpField]
relRowFields = traverse relRowField

relRowField :: EpField -> PosM RelEpField
relRowField (FieldConcrete colonPos fname fls) = FieldConcrete <$> mkRelRowPos colonPos <*> relRowName fname <*> relRowFieldLines fls
relRowField (SectionConcrete sname sargs fs) = SectionConcrete <$> relRowName sname <*> relRowSecArgs sargs <*> relRowFields fs

relRowName :: Name (WithComments Position) -> PosM (Name (WithComments RelRowPos))
relRowName (Name cmtPos name) = Name <$> relRowCommentsPos cmtPos <*> pure name

relRowFieldLines :: [EpFieldLine] -> PosM [RelEpFieldLine]
relRowFieldLines = traverse relRowFieldLine
relRowFieldLine :: EpFieldLine -> PosM RelEpFieldLine
relRowFieldLine (FieldLine cmtPos bs) = FieldLine <$> relRowCommentsPos cmtPos <*> pure bs

relRowSecArgs :: [EpSecArg] -> PosM [RelEpSecArg]
relRowSecArgs = traverse relRowSecArg
relRowSecArg :: EpSecArg -> PosM RelEpSecArg
relRowSecArg (SecArgName ann bs) = SecArgName <$> relRowCommentsPos ann <*> pure bs
relRowSecArg (SecArgStr ann bs) = SecArgStr <$> relRowCommentsPos ann <*> pure bs
relRowSecArg (SecArgOther ann bs) = SecArgOther <$> relRowCommentsPos ann <*> pure bs

-- Relative Field Generation.

-- Primitives.

relRowCommentsPos :: WithComments Position -> PosM (WithComments RelRowPos)
relRowCommentsPos (WithComments pre post p) = WithComments <$> relRowComments pre <*> relRowComments post <*> mkRelRowPos p

relRowComments :: [Comment Position] -> PosM [Comment RelRowPos]
relRowComments = traverse relRowComment
relRowComment :: Comment Position -> PosM (Comment RelRowPos)
relRowComment (Comment bs pos) = Comment bs <$> mkRelRowPos pos

mkRelRowPos :: Position -> PosM RelRowPos
mkRelRowPos (Position r c) = gets (\(Position r0 _) -> RelRowPos (r - r0) c)

offsetColByBS :: BS.ByteString -> ColM BS.ByteString
offsetColByBS bs = do
  modify $ \s -> s { genRFSCurColumn = genRFSCurColumn s + (BS8.length bs) }
  pure bs

carriageReturn :: ColM ()
carriageReturn = modify $ \s -> s { genRFSCurColumn = genRFSCurIndent s }

-- TODO(leana8959): control on the indentation size
indent :: ColM ()
indent = modify $ \s -> s { genRFSCurIndent = genRFSCurIndent s + 2 }

dedent :: ColM ()
dedent = modify $ \s -> s { genRFSCurIndent = max 0 (genRFSCurIndent s - 2) }

indented :: ColM a -> ColM a
indented x = indent *> x <* dedent

-- Higher level abstractions.

mkRelColField
  :: Name ()
  -> [BS.ByteString] -- ^ Comments to the 'Name'
  -> [BS.ByteString] -- ^ FieldLines
  -> ColM RelEpField
mkRelColField name cmts bs = do
  name' <- mkRelColPosName name cmts
  colonPos <- (\s -> RelRowPos (genRFSCurColumn s) 0) <$> get
  fls <- indented (mkRelColFieldLines bs)
  pure (FieldConcrete colonPos name' fls)

mkRelColFieldLines :: [BS.ByteString] -> ColM [RelEpFieldLine]
mkRelColFieldLines = traverse mkRelColFieldLine

mkRelColFieldLine :: BS.ByteString -> ColM RelEpFieldLine
mkRelColFieldLine bs = do
  fl <- flip FieldLine bs . WithComments [] [] . (\s -> RelRowPos (genRFSCurColumn s) 1) <$> get
  carriageReturn
  pure fl

mkComments :: [BS.ByteString] -> ColM [Comment RelRowPos]
mkComments = traverse mkComment

mkComment :: BS.ByteString -> ColM (Comment RelRowPos)
mkComment bs = do
  cmt <- Comment ("-- " <> bs) . (\s -> RelRowPos (genRFSCurColumn s) 1) <$> get
  carriageReturn
  pure cmt

mkRelColPosName :: Name () -> [BS.ByteString] -> ColM (Name (WithComments RelRowPos))
mkRelColPosName name cmts = do
  cmts' <- mkComments cmts
  name' <- (<$ name) . WithComments cmts' [] . (\s -> RelRowPos (genRFSCurColumn s) 1) <$> get
  offsetColByBS (getName name')
  pure name'

mkRelColSection
  :: Name ()
  -> [SectionArg ()]
  -> [BS.ByteString] -- ^ Comments to the 'Name'
  -> [ColM RelEpField]
  -> ColM RelEpField
mkRelColSection name args cmts fs = do
  name' <- mkRelColPosName name cmts
  args' <- mkRelColSecArgs args
  -- There are no colons in sections.
  fs' <- indented (sequence fs)
  pure (SectionConcrete name' args' fs')

mkRelColSecArgs :: [SectionArg ()] -> ColM [RelEpSecArg]
mkRelColSecArgs = traverse mkRelColSecArg

mkRelColSecArg :: SectionArg () -> ColM RelEpSecArg
mkRelColSecArg arg = do
  arg' <- (<$ arg) . WithComments [] [] . (\s -> RelRowPos (genRFSCurColumn s) 1) <$> get
  offsetColByBS (sectionArgBS arg')
  pure arg'
