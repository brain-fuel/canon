-- | Generators for the model and every file canon reads, so properties cover the whole shape.
module Canon.Model.Gen
  ( genPosition
  , genSpan
  , genIdSegment
  , genUnitId
  , genDecisionId
  , genReferenceKey
  , genEvidence
  , genPath
  , genPlainText
  , genUTCTime
  , genWhat
  , genHow
  , genWhere
  , genWhy
  , genWho
  , genWhen
  , genAnswer
  , genCodeUnit
  , genDecisionOver
  , genModel
  , genReference
  , genRegistry
  , genConfig
  , genProfile
  , genFinding
  , genVersion
  , genDecisionEntry
  , genLedger
  , genVerdict
  , genAssessment
  , genVettingEntry
  , genVettingEntries
  , genVetting
  , genVettingKey
  ) where

import Canon.Config (Config (..), LedgerOrder (..), Runtime (..), Taxes (..), builtinKinds)
import Canon.Decisions (DecisionEntry (..), DecisionStatus (..), Ledger (..))
import Canon.Profile
import Canon.Model.Finding (Finding (..))
import Canon.Git.Provider (GitError (..))
import Canon.Git.Parse (GitParseError (..))
import Canon.Antlr4.Syntax (Name (..))
import Canon.Version (PreReleaseIdentifier (..), Version (..), renderVersion)
import Canon.Git.Gen (genCommitHash, genPerson)
import Canon.Vetting (Vetting (..), VettingEntry (..))
import Canon.Model
import Canon.Registry (Reference (..), Registry (..))
import Canon.Span
import Data.Char (isPrint)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hedgehog (Gen)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

-- | A position.
genPosition :: Gen Position
genPosition = Position <$> Gen.int (Range.linear 1 500) <*> Gen.int (Range.linear 1 120)

-- | A span with its end after its start.
genSpan :: Gen Span
genSpan = do
  a <- genPosition
  b <- genPosition
  pure (Span (min a b) (max a b))

-- | A valid id segment.
genIdSegment :: Gen Text
genIdSegment = Gen.text (Range.linear 1 10) Gen.alphaNum

nonEmptyOf :: Range.Range Int -> Gen a -> Gen (NonEmpty a)
nonEmptyOf range gen = NonEmpty.fromList <$> Gen.list (Range.linear 1 (Range.upperBound 99 range)) gen

-- | A unit id.
genUnitId :: Gen UnitId
genUnitId = UnitId <$> nonEmptyOf (Range.linear 1 4) genIdSegment

-- | A decision id.
genDecisionId :: Gen DecisionId
genDecisionId = DecisionId <$> genUnitId

-- | A valid key.
genReferenceKey :: Gen ReferenceKey
genReferenceKey = do
  name <-
    Gen.choice
      [ T.singleton <$> Gen.alphaNum
      , (\first middle final -> T.concat [T.singleton first, middle, T.singleton final])
          <$> Gen.alphaNum
          <*> Gen.text (Range.linear 0 8) (Gen.frequency [(8, Gen.alphaNum), (1, Gen.element ("._-" :: String))])
          <*> Gen.alphaNum
      ]
  -- a key of a ledger entry has its namespace, dec/x or req/x, and any other has none
  namespace <- Gen.element ["", "", "dec/", "req/"]
  pure (ReferenceKey (namespace <> name))
-- | A file path.
genPath :: Gen FilePath
genPath = T.unpack <$> Gen.text (Range.linear 1 20) (Gen.frequency [(5, Gen.alphaNum), (1, Gen.element ("/._-" :: String))])

-- | Printable text.
genPlainText :: Gen Text
genPlainText = Gen.text (Range.linear 0 30) (Gen.filter isPrint Gen.unicode)

-- | A whole-second time, so ISO round trips exactly.
genUTCTime :: Gen UTCTime
genUTCTime = posixSecondsToUTCTime . fromInteger <$> Gen.integral (Range.linear 0 2000000000)

-- | Evidence of any source.
genEvidence :: Gen Evidence
genEvidence =
  Gen.choice
    [ DerivedFromGit <$> Gen.enumBounded
    , DerivedFromParse <$> genPath
    , Verified <$> (Verification <$> Gen.enumBounded <*> genPlainText)
    , Asserted <$> (Assertion <$> genPath <*> genSpan)
    ]

-- | A What.
genWhat :: Gen What
genWhat = What <$> genIdSegment <*> (UnitKind <$> genIdSegment) <*> Gen.maybe genPlainText

-- | A How.
genHow :: Gen How
genHow = Gen.choice [HowText <$> genPlainText, HowAt <$> genSpan]

-- | A Where.
genWhere :: Gen Where
genWhere = Where <$> genPath <*> genSpan <*> Gen.list (Range.linear 0 3) genIdSegment <*> Gen.maybe (Gen.int (Range.linear 0 100))

-- | A Why.
genWhy :: Gen Why
genWhy = Why <$> genPlainText <*> Gen.list (Range.linear 0 3) genReferenceKey <*> Gen.list (Range.linear 0 2) genReferenceKey

genAttribution :: Gen Attribution
genAttribution = Attribution <$> genPerson <*> Gen.list (Range.linear 1 3) genCommitHash

-- | A Who.
genWho :: Gen Who
genWho = Who <$> Gen.list (Range.linear 0 3) genAttribution <*> Gen.list (Range.linear 0 3) genAttribution

genChange :: Gen Change
genChange = Change <$> genCommitHash <*> genUTCTime

-- | A When.
genWhen :: Gen When
genWhen = When <$> genChange <*> genChange <*> Gen.maybe genIdSegment

-- | An answer with evidence.
genAnswer :: Gen a -> Gen (Answer a Evidence)
genAnswer gen = Answer <$> gen <*> genEvidence

-- | A bounded-depth unit tree.
genCodeUnit :: Gen (CodeUnit Evidence)
genCodeUnit =
  Gen.recursive
    Gen.choice
    [genCodeUnitWith (pure [])]
    [genCodeUnitWith (Gen.list (Range.linear 0 3) genCodeUnit)]

genCodeUnitWith :: Gen [CodeUnit Evidence] -> Gen (CodeUnit Evidence)
genCodeUnitWith genChildren =
  CodeUnit
    <$> genUnitId
    <*> genAnswer genWhat
    <*> genAnswer genHow
    <*> genAnswer genWhere
    <*> Gen.maybe (genAnswer genWho)
    <*> Gen.maybe (genAnswer genWhen)
    <*> Gen.enumBounded
    <*> Gen.bool
    <*> genChildren

-- | A decision over known unit ids, sometimes dangling.
genDecisionOver :: [UnitId] -> Gen (Decision Evidence)
genDecisionOver known =
  Decision
    <$> genDecisionId
    <*> nonEmptyOf (Range.linear 1 2) (if null known then genUnitId else Gen.frequency [(9, Gen.element known), (1, genUnitId)])
    <*> genAnswer genWhy
    <*> genWhere
    <*> Gen.maybe (genAnswer genAssessment)

-- | A verdict.
genVerdict :: Gen Verdict
genVerdict = Gen.element [Pending, Good, Bad, Deferred]

-- | An assessment.
genAssessment :: Gen Assessment
genAssessment = Assessment <$> genVerdict <*> Gen.maybe genPerson <*> Gen.maybe genUTCTime <*> Gen.maybe genCommitHash <*> Gen.list (Range.linear 0 2) genPerson

-- | A vetting key of any kind.
genVettingKey :: Gen VettingKey
genVettingKey = Gen.choice [CommentKey <$> genDecisionId, LedgerKey <$> genReferenceKey, RegistryKey <$> genReferenceKey, DocKey <$> genPath]

-- | A vetting entry.
genVettingEntry :: Gen VettingEntry
genVettingEntry = VettingEntry <$> genVerdict <*> (("sha256:" <>) <$> Gen.text (Range.singleton 16) Gen.hexit) <*> Gen.maybe genVersion <*> Gen.maybe genPlainText <*> Gen.maybe genPlainText

-- | The entries of one vetting file.
genVettingEntries :: Gen (Map.Map VettingKey VettingEntry)
genVettingEntries = Map.fromList <$> Gen.list (Range.linear 0 4) ((,) <$> genVettingKey <*> genVettingEntry)

-- | A vetting directory of up to three files, each key in one file only.
genVetting :: Gen Vetting
genVetting = do
  files <- Gen.map (Range.linear 0 3) ((,) <$> Gen.element ["comment/a.edn", "comment/src/b.hs.edn", "ledger/canonical_decisions.edn"] <*> genVettingEntries)
  pure (Vetting (snd (Map.mapAccum disjoint Map.empty files)))
  where
    disjoint seen entries = (Map.union seen entries, Map.difference entries seen)

-- | A model whose decisions mostly name its own units.
genModel :: Gen (Model Evidence)
genModel = do
  units <- Gen.list (Range.linear 0 3) genCodeUnit
  let known = map unitId (concatMap allUnits units)
  Model
    <$> genIdSegment
    <*> Gen.maybe genIdSegment
    <*> Gen.maybe genIdSegment
    <*> pure units
    <*> Gen.list (Range.linear 0 3) (genDecisionOver known)

-- | A reference.
genReference :: Gen Reference
genReference = Reference <$> Gen.enumBounded <*> genPlainText <*> genPlainText

-- | A registry.
genRegistry :: Gen Registry
genRegistry = Registry . Map.fromList <$> Gen.list (Range.linear 0 5) ((,) <$> genReferenceKey <*> genReference)

-- | A configuration, as the YAML of before canon 0.4.0 can hold it: the ledger order is canon.edn alone.
genConfig :: Gen Config
genConfig =
  Config
    <$> Gen.maybe genIdSegment
    <*> genPath
    <*> genPath
    <*> genPath
    <*> Gen.list (Range.linear 0 3) (T.pack <$> genPath)
    <*> Gen.list (Range.linear 0 3) (Gen.element ["vendor/", "!vendor/gen/", "third_party/**/*.proto", "src/a.txt", "/node_modules"])
    <*> genPath
    <*> (Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> genIdSegment <*> genProfile))
    <*> (flip Map.union builtinKinds . Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> genKindWord <*> (Map.fromList <$> Gen.list (Range.linear 1 3) ((,) <$> genKindWord <*> Gen.enumBounded))))
    <*> genPath
    <*> genPath
    <*> Gen.maybe (Runtime <$> genIdSegment <*> genPath <*> genPath <*> genPath <*> Gen.maybe genPlainText)
    <*> Gen.maybe (renderVersion <$> genVersion)
    <*> (Taxes <$> Gen.enumBounded)
    <*> Gen.element ["v*", "release-*", "hosts/go/v*"]
    <*> pure LedgerFanIn
    <*> (Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> genIdSegment <*> Gen.list (Range.linear 1 2) genIdSegment))
    <*> pure []

-- | A kind or verdict word: lower-case letters, digits, and hyphens, never one of canon's prefixes.
genKindWord :: Gen Text
genKindWord = Gen.element ["mutant", "observability", "unreviewed", "logical-equivalency", "gap", "needs-research"]

-- | A semantic version.
genVersion :: Gen Version
genVersion =
  Version
    <$> genNumber
    <*> genNumber
    <*> genNumber
    <*> Gen.list (Range.linear 0 3) genPreReleaseIdentifier
    <*> Gen.list (Range.linear 0 2) genIdentifierText
  where
    genNumber = Gen.integral (Range.linear 0 20)
    genPreReleaseIdentifier =
      Gen.choice
        [ NumericIdentifier <$> genNumber
        , AlphanumericIdentifier <$> Gen.filter (not . T.all (`elem` ['0' .. '9'])) genIdentifierText
        ]
    genIdentifierText = Gen.text (Range.linear 1 6) (Gen.frequency [(8, Gen.alphaNum), (1, pure '-')])

-- | A ledger entry consistent with its status.
genDecisionEntry :: Gen DecisionEntry
genDecisionEntry = do
  status <- Gen.enumBounded
  question <- genPlainText
  answer <- if status == Open then Gen.maybe genPlainText else Just <$> genPlainText
  opened <- genVersion
  revisit <- if status == Open then Just <$> genVersion else Gen.maybe genVersion
  decided <- if status == Open then Gen.maybe genVersion else Just <$> genVersion
  by <- if status == Superseded then Just <$> genReferenceKey else pure Nothing
  refs <- Gen.list (Range.linear 0 3) genReferenceKey
  units <- Gen.list (Range.linear 0 2) genUnitId
  pure (DecisionEntry status question answer opened revisit decided by refs units)

-- | A ledger.
genLedger :: Gen Ledger
genLedger = Ledger . Map.fromList <$> Gen.list (Range.linear 0 4) ((,) <$> genReferenceKey <*> genDecisionEntry)

-- | A profile.
genProfile :: Gen Profile
genProfile =
  Profile
    <$> Gen.list (Range.linear 1 2) (T.cons '.' <$> genIdSegment)
    <*> Gen.choice [CombinedGrammarFile <$> genPath, SplitGrammarFiles <$> genPath <*> genPath]
    <*> (Name <$> genIdSegment)
    <*> Gen.list (Range.linear 0 3) genUnitRule
    <*> genCommentSyntax
    <*> (Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> (T.cons '.' <$> genIdSegment) <*> (T.cons '.' <$> genIdSegment)))
    <*> (Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> genIdSegment <*> genEmbedding))
    <*> (Map.fromList <$> Gen.list (Range.linear 0 2) ((,) <$> genIdSegment <*> Gen.list (Range.linear 1 2) genIdSegment))
    <*> Gen.list (Range.linear 0 2) ((<> ".*.yaml") <$> genIdSegment)
    <*> pure Map.empty
    <*> pure []
  where
    genCommentSyntax = (CommentSyntax <$> Gen.maybe genIdSegment <*> Gen.maybe genIdSegment <*> Gen.maybe genIdSegment <*> Gen.list (Range.linear 0 2) genIdSegment <*> Gen.list (Range.linear 0 2) genIdSegment <*> Gen.list (Range.linear 0 2) genIdSegment <*> Gen.list (Range.linear 0 2) genIdSegment <*> Gen.list (Range.linear 0 2) genIdSegment <*> Gen.maybe ((,) <$> genIdSegment <*> genIdSegment) <*> Gen.bool <*> Gen.list (Range.linear 0 2) genIdSegment)
    genEmbedding =
      Embedding
        <$> genIdSegment
        <*> genCommentSyntax
        <*> Gen.int (Range.linear 40 120)
        <*> (DocStyle <$> genIdSegment <*> genIdSegment <*> genIdSegment <*> genIdSegment <*> Gen.element ["haddock", "plain"])
    genUnitRule =
      UnitRule
        <$> (Name <$> genIdSegment)
        <*> genIdSegment
        <*> Gen.choice [NameFromToken <$> (Name <$> genIdSegment) <*> Gen.int (Range.linear 1 3), NameFromDirectToken <$> (Name <$> genIdSegment) <*> Gen.int (Range.linear 1 3), NameFromRule . Name <$> genIdSegment, pure NameFromOrdinal]
        <*> Gen.bool
        <*> Gen.maybe ((,) <$> Gen.maybe (Name <$> genIdSegment) <*> Gen.list (Range.linear 1 3) genIdSegment)
        <*> Gen.bool

-- | A finding of any kind.
genFinding :: Gen Finding
genFinding =
  Gen.choice
    [ UnresolvedReference <$> genDecisionId <*> genWhere <*> genReferenceKey
    , UnresolvedLedgerReference <$> genPath <*> genSpan <*> genReferenceKey <*> Gen.maybe genReferenceKey
    , DanglingDecision <$> genDecisionId <*> genWhere <*> genUnitId
    , BlockUndeclared <$> genPath <*> Gen.int (Range.linear 1 500)
    , BlockDoesNotDefine <$> genPath <*> Gen.int (Range.linear 1 500) <*> genIdSegment
    , BlockCarriesComment <$> genPath <*> Gen.int (Range.linear 1 500)
    , BlockLanguageUnknown <$> genPath <*> Gen.int (Range.linear 1 500) <*> genIdSegment
    , TangledStale <$> genPath
    , FrontMatterMissing <$> genPath
    , DocKindInvalid <$> genPath <*> genIdSegment
    , DocQuadrantMismatch <$> genPath <*> genIdSegment
    , DocIdInvalid <$> genPath <*> genIdSegment
    , DocIdDuplicate <$> genIdSegment <*> genPath <*> genPath
    , CanonVersionMismatch <$> (renderVersion <$> genVersion) <*> (renderVersion <$> genVersion)
    , VideoKeyNotVideo <$> genPath <*> genReferenceKey
    , CommentPending <$> genDecisionId <*> genWhere
    , CommentStale <$> genDecisionId <*> genWhere
    , CommentBad <$> genDecisionId <*> genWhere <*> Gen.maybe genPlainText
    , CommentDeferred <$> genDecisionId <*> genWhere <*> (renderVersion <$> genVersion)
    , CommentDeferredPastRevisit <$> genDecisionId <*> genWhere <*> (renderVersion <$> genVersion) <*> (renderVersion <$> genVersion)
    , VerdictWithoutRevisit <$> genDecisionId <*> genWhere
    , VerdictOrphan <$> genVettingKey
    , VerdictUncommitted <$> genVettingKey
    , UncommittedFile <$> genPath
    , UncommittedLines <$> genPath <*> Gen.int (Range.linear 1 500)
    , MaterialPending <$> genVettingKey
    , MaterialStale <$> genVettingKey
    , MaterialBad <$> genVettingKey <*> Gen.maybe genPlainText
    , MaterialDeferred <$> genVettingKey <*> (renderVersion <$> genVersion)
    , MaterialDeferredPastRevisit <$> genVettingKey <*> (renderVersion <$> genVersion) <*> (renderVersion <$> genVersion)
    , MaterialWithoutRevisit <$> genVettingKey
    , TestWithoutRequirement <$> genUnitId <*> genWhere
    , RequirementUntested <$> genReferenceKey
    , MissingCanonicalComment <$> genUnitId <*> genWhere
    , OrphanDocComment <$> genPath <*> genSpan
    , GitUnavailable <$> genPath <*> Gen.choice [pure GitNotFound, GitFailed <$> Gen.int (Range.linear 1 255) <*> genPlainText, GitUnparsable . GitParseError <$> genPlainText]
    , DecisionPastRevisit <$> genReferenceKey <*> genIdSegment <*> genIdSegment
    , DecisionUncited <$> genReferenceKey
    , DecisionSuccessorNotDecided <$> genReferenceKey <*> genReferenceKey
    , DecisionCitedWhileOpen <$> genDecisionId <*> genWhere <*> genReferenceKey
    , DecisionKeyCollision <$> genReferenceKey
    , DecisionUnitMissing <$> genReferenceKey <*> genUnitId
    , ExtractionFailed <$> genPath <*> genPlainText
    , LicenseKeyNotLicense <$> genDecisionId <*> genWhere <*> genReferenceKey
    , LicenseTextWithoutKey <$> genDecisionId <*> genWhere
    ]
