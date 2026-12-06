-- | Every finding canon can report is one constructor here, with its severity and rendering, so a
-- finding cannot exist without a message.
module Canon.Model.Finding
  ( Finding (..)
  , Severity (..)
  , findingSeverity
  , renderFinding
  , findingPending
  , findingKey
  , findingLocation
  ) where

import Canon.Git.Provider (GitError, renderGitError)
import Canon.Model.Answer (Where (..))
import Canon.Model.Id
import Canon.Span (Position (..), Span (..))
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Text (Text)
import qualified Data.Text as T

-- | The findings, one constructor each.
data Finding
  = UnresolvedReference DecisionId Where ReferenceKey
  | UnresolvedLedgerReference FilePath Span ReferenceKey (Maybe ReferenceKey)
  | DanglingDecision DecisionId Where UnitId
  | MissingCanonicalComment UnitId Where
  | OrphanDocComment FilePath Span
  | GitUnavailable FilePath GitError
  | UncommittedFile FilePath
  | UncommittedLines FilePath Int
  | DecisionPastRevisit ReferenceKey Text Text
  | DecisionUncited ReferenceKey
  | DecisionSuccessorNotDecided ReferenceKey ReferenceKey
  | DecisionCitedWhileOpen DecisionId Where ReferenceKey
  | DecisionKeyCollision ReferenceKey
  | DecisionUnitMissing ReferenceKey UnitId
  | ExtractionFailed FilePath Text
  | LicenseKeyNotLicense DecisionId Where ReferenceKey
  | LicenseTextWithoutKey DecisionId Where
  | CommentPending DecisionId Where
  | CommentStale DecisionId Where
  | CommentBad DecisionId Where (Maybe Text)
  | CommentDeferred DecisionId Where Text
  | CommentDeferredPastRevisit DecisionId Where Text Text
  | VerdictWithoutRevisit DecisionId Where
  | VerdictOrphan VettingKey
  | VerdictUncommitted VettingKey
  | MaterialPending VettingKey
  | MaterialStale VettingKey
  | MaterialBad VettingKey (Maybe Text)
  | MaterialDeferred VettingKey Text
  | MaterialDeferredPastRevisit VettingKey Text Text
  | MaterialWithoutRevisit VettingKey
  | TestWithoutRequirement UnitId Where
  | RequirementUntested ReferenceKey
  | KindPending VettingKey
  | KindUndeclared VettingKey
  | VerdictUnknown VettingKey Text
  | Exempt Text Text Text Text
  | ExemptionExpired Text Text Text
  | CanonVersionMismatch Text Text
  | BlockUndeclared FilePath Int
  | BlockDoesNotDefine FilePath Int Text
  | BlockCarriesComment FilePath Int
  | BlockLanguageUnknown FilePath Int Text
  | TangledStale FilePath
  | FrontMatterMissing FilePath
  | DocKindInvalid FilePath Text
  | DocQuadrantMismatch FilePath Text
  | DocIdInvalid FilePath Text
  | DocIdDuplicate Text FilePath FilePath
  | VideoKeyNotVideo FilePath ReferenceKey
  | RoundTripDiffers FilePath Int Int Text Text
  | RoundTripNoTree FilePath Text
  | NotCanonicalForm FilePath
  | CanonicalFormRefused FilePath Text
  deriving (Eq, Ord, Show)

-- | Failing findings fail the check; informational ones do not.
data Severity = Failing | Informational
  deriving (Eq, Ord, Show)

-- | The severity of each finding, decided in one place.
findingSeverity :: Finding -> Severity
findingSeverity f = case f of
  DecisionUncited _ -> Informational
  DecisionCitedWhileOpen {} -> Informational
  LicenseTextWithoutKey {} -> Informational
  CommentDeferred {} -> Informational
  MaterialDeferred {} -> Informational
  VerdictUncommitted _ -> Informational
  UncommittedFile _ -> Informational
  UncommittedLines _ _ -> Informational
  Exempt {} -> Informational
  _ -> Failing

-- | Renders a finding as path, line, column, and message.
renderFinding :: Finding -> Text
renderFinding f = case f of
  UnresolvedReference d w k ->
    at (wherePath w) (whereSpan w) (T.concat ["unresolved reference ", referenceKeyText k, " in ", renderDecisionId d])
  UnresolvedLedgerReference path sp k near ->
    at path sp (T.concat ["unresolved reference ", referenceKeyText k, " in the prose of a ledger", maybe "" (\n -> "; did you mean " <> referenceKeyText n <> "?") near])
  DanglingDecision d w u ->
    at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " refers to missing unit ", renderUnitId u])
  MissingCanonicalComment u w ->
    at (wherePath w) (whereSpan w) ("missing canonical comment on " <> renderUnitId u)
  OrphanDocComment path sp -> at path sp "doc comment is not attached to any unit"
  GitUnavailable path err -> T.concat [T.pack path, ": ", renderGitError err]
  UncommittedFile path -> T.concat [T.pack path, ": not committed, so its material has no author or date yet"]
  UncommittedLines path n -> T.concat [T.pack path, ": ", T.pack (show n), if n == 1 then " line is not committed, so it adds" else " lines are not committed, so they add", " no author or date yet"]
  DecisionPastRevisit k revisit current ->
    T.concat ["decision ", referenceKeyText k, " is open past its revisit version ", revisit, " at version ", current]
  DecisionUncited k -> T.concat ["decision ", referenceKeyText k, " is decided but no canonical comment cites it"]
  DecisionSuccessorNotDecided k by ->
    T.concat ["decision ", referenceKeyText k, " is superseded by ", referenceKeyText by, ", which is not decided"]
  DecisionCitedWhileOpen d w k ->
    at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " cites open decision ", referenceKeyText k])
  DecisionKeyCollision k -> T.concat ["key ", referenceKeyText k, " is both a reference and a decision"]
  DecisionUnitMissing k u -> T.concat ["decision ", referenceKeyText k, " names missing unit ", renderUnitId u]
  ExtractionFailed path message -> T.concat [T.pack path, ": ", message]
  LicenseKeyNotLicense d w k ->
    at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " cites ", referenceKeyText k, " as a license but the registry entry is not a license"])
  LicenseTextWithoutKey d w ->
    at (wherePath w) (whereSpan w) (renderDecisionId d <> " reads like a license or copyright notice but cites no license key")
  CommentPending d w -> at (wherePath w) (whereSpan w) (renderDecisionId d <> " is pending vetting")
  CommentStale d w -> at (wherePath w) (whereSpan w) (renderDecisionId d <> " changed since its verdict and is pending vetting again")
  CommentBad d w note -> at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " was vetted bad", maybe "" (": " <>) note])
  CommentDeferred d w revisit -> at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " is deferred until ", revisit])
  CommentDeferredPastRevisit d w revisit current ->
    at (wherePath w) (whereSpan w) (T.concat [renderDecisionId d, " is deferred past its revisit version ", revisit, " at version ", current])
  VerdictWithoutRevisit d w -> at (wherePath w) (whereSpan w) (renderDecisionId d <> " is deferred without a revisit version")
  VerdictOrphan k -> T.concat ["verdict for ", renderVettingKey k, " names canonical material that no longer exists"]
  VerdictUncommitted k -> T.concat ["verdict for ", renderVettingKey k, " is not committed, so its signer is unknown"]
  MaterialPending k -> materialName k <> " is pending sign-off"
  MaterialStale k -> materialName k <> " changed since its verdict and is pending sign-off again"
  MaterialBad k note -> T.concat [materialName k, " was vetted bad", maybe "" (": " <>) note]
  MaterialDeferred k revisit -> T.concat [materialName k, " is deferred until ", revisit]
  MaterialDeferredPastRevisit k revisit current -> T.concat [materialName k, " is deferred past its revisit version ", revisit, " at version ", current]
  MaterialWithoutRevisit k -> materialName k <> " is deferred without a revisit version"
  TestWithoutRequirement u w -> at (wherePath w) (whereSpan w) ("test " <> renderUnitId u <> " cites no requirement")
  RequirementUntested k -> T.concat ["requirement ", referenceKeyText k, " is cited by no test"]
  KindPending k -> materialName k <> " is pending sign-off"
  KindUndeclared k -> materialName k <> " is of a kind canon.edn does not declare"
  VerdictUnknown k w -> T.concat [materialName k, " carries the verdict word ", w, ", which its kind does not declare"]
  Exempt what pat revisit reason -> T.concat [what, " is exempt under ", pat, " until ", revisit, ": ", reason]
  ExemptionExpired pat revisit current -> T.concat ["exemption ", pat, " is past its revisit version ", revisit, " at version ", current]
  CanonVersionMismatch declared running -> T.concat ["canon.edn says this project was assessed with canon ", declared, ", but this is canon ", running, "; ids, digests, and vetting files are only comparable within one canon version, so check with canon ", declared, " or re-ingest and set canon: ", running]
  BlockUndeclared path line -> atLine path line "block declares no def= or part=; every block says what it defines"
  BlockDoesNotDefine path line name -> atLine path line ("block declares def=" <> name <> " but defines no unit of that name")
  BlockCarriesComment path line -> atLine path line "comment in a block; prose belongs in the page, and a fact written twice is one fact and one future lie"
  BlockLanguageUnknown path line language -> atLine path line ("block tangles a language the profile does not embed: " <> language)
  TangledStale path -> T.pack path <> " differs from what its pages tangle to; run canon tangle"
  FrontMatterMissing path -> T.pack path <> ": a page begins with front matter naming its id and kind"
  DocKindInvalid path k -> T.pack path <> ": the kind " <> k <> " is not tutorial, how-to, reference, or explanation"
  DocQuadrantMismatch path k -> T.pack path <> ": a page of kind " <> k <> " lives under the directory of that kind"
  DocIdInvalid path i -> T.pack path <> ": the id " <> i <> " is not lowercase words joined by dots"
  DocIdDuplicate i a b -> T.concat ["the id ", i, " names two pages: ", T.pack a, " and ", T.pack b]
  RoundTripDiffers path line column expected got ->
    T.concat [T.pack path, ":", T.pack (show line), ":", T.pack (show column), ": round trip: the tree prints back differently, expected ", expected, " but got ", got]
  RoundTripNoTree path message -> T.concat [T.pack path, ": round trip: no tree was built for the file, so its bytes are not in the repository IR: ", message]
  NotCanonicalForm path -> T.concat [T.pack path, ": not in canonical form; run `canon fmt ", T.pack path, "`"]
  CanonicalFormRefused path why -> T.concat [T.pack path, ": canon fmt cannot write the canonical form of this file: ", why]
  VideoKeyNotVideo path k -> T.pack path <> ": video names " <> referenceKeyText k <> ", which is not a reference of kind video"
  where
    materialName k = case k of
      CommentKey d -> "comment " <> renderDecisionId d
      LedgerKey r -> "decision " <> referenceKeyText r
      RegistryKey r -> "reference " <> referenceKeyText r
      KindKey kind i -> kind <> " " <> i
      DocKey path -> "page " <> T.pack path
    atLine path line message = T.concat [T.pack path, ":", T.pack (show line), ": ", message]
    at path (Span (Position line column) _) message =
      T.concat [T.pack path, ":", T.pack (show line), ":", T.pack (show column), ": ", message]

instance ToJSON Finding where
  toJSON f = case f of
    UnresolvedReference d w k -> object ["decision" .= d, "key" .= k, "kind" .= ("unresolvedReference" :: Text), "where" .= w]
    UnresolvedLedgerReference path sp k near -> object ["kind" .= ("unresolvedLedgerReference" :: Text), "key" .= k, "near" .= near, "path" .= path, "span" .= sp]
    DanglingDecision d w u -> object ["decision" .= d, "kind" .= ("danglingDecision" :: Text), "unit" .= u, "where" .= w]
    MissingCanonicalComment u w -> object ["kind" .= ("missingCanonicalComment" :: Text), "unit" .= u, "where" .= w]
    OrphanDocComment path sp -> object ["kind" .= ("orphanDocComment" :: Text), "path" .= path, "span" .= sp]
    GitUnavailable path err -> object ["error" .= err, "kind" .= ("gitUnavailable" :: Text), "path" .= path]
    UncommittedFile path -> object ["kind" .= ("uncommittedFile" :: Text), "path" .= path]
    UncommittedLines path n -> object ["count" .= n, "kind" .= ("uncommittedLines" :: Text), "path" .= path]
    DecisionPastRevisit k revisit current -> object ["current" .= current, "key" .= k, "kind" .= ("decisionPastRevisit" :: Text), "revisit" .= revisit]
    DecisionUncited k -> object ["key" .= k, "kind" .= ("decisionUncited" :: Text)]
    DecisionSuccessorNotDecided k by -> object ["by" .= by, "key" .= k, "kind" .= ("decisionSuccessorNotDecided" :: Text)]
    DecisionCitedWhileOpen d w k -> object ["decision" .= d, "key" .= k, "kind" .= ("decisionCitedWhileOpen" :: Text), "where" .= w]
    DecisionKeyCollision k -> object ["key" .= k, "kind" .= ("decisionKeyCollision" :: Text)]
    DecisionUnitMissing k u -> object ["key" .= k, "kind" .= ("decisionUnitMissing" :: Text), "unit" .= u]
    ExtractionFailed path message -> object ["kind" .= ("extractionFailed" :: Text), "message" .= message, "path" .= path]
    LicenseKeyNotLicense d w k -> object ["decision" .= d, "key" .= k, "kind" .= ("licenseKeyNotLicense" :: Text), "where" .= w]
    LicenseTextWithoutKey d w -> object ["decision" .= d, "kind" .= ("licenseTextWithoutKey" :: Text), "where" .= w]
    CommentPending d w -> object ["decision" .= d, "kind" .= ("commentPending" :: Text), "where" .= w]
    CommentStale d w -> object ["decision" .= d, "kind" .= ("commentStale" :: Text), "where" .= w]
    CommentBad d w note -> object ["decision" .= d, "kind" .= ("commentBad" :: Text), "note" .= note, "where" .= w]
    CommentDeferred d w revisit -> object ["decision" .= d, "kind" .= ("commentDeferred" :: Text), "revisit" .= revisit, "where" .= w]
    CommentDeferredPastRevisit d w revisit current -> object ["current" .= current, "decision" .= d, "kind" .= ("commentDeferredPastRevisit" :: Text), "revisit" .= revisit, "where" .= w]
    VerdictWithoutRevisit d w -> object ["decision" .= d, "kind" .= ("verdictWithoutRevisit" :: Text), "where" .= w]
    VerdictOrphan k -> object ["key" .= k, "kind" .= ("verdictOrphan" :: Text)]
    VerdictUncommitted k -> object ["key" .= k, "kind" .= ("verdictUncommitted" :: Text)]
    MaterialPending k -> object ["key" .= k, "kind" .= ("materialPending" :: Text)]
    MaterialStale k -> object ["key" .= k, "kind" .= ("materialStale" :: Text)]
    MaterialBad k note -> object ["key" .= k, "kind" .= ("materialBad" :: Text), "note" .= note]
    MaterialDeferred k revisit -> object ["key" .= k, "kind" .= ("materialDeferred" :: Text), "revisit" .= revisit]
    MaterialDeferredPastRevisit k revisit current -> object ["current" .= current, "key" .= k, "kind" .= ("materialDeferredPastRevisit" :: Text), "revisit" .= revisit]
    MaterialWithoutRevisit k -> object ["key" .= k, "kind" .= ("materialWithoutRevisit" :: Text)]
    TestWithoutRequirement u w -> object ["kind" .= ("testWithoutRequirement" :: Text), "unit" .= u, "where" .= w]
    RequirementUntested k -> object ["key" .= k, "kind" .= ("requirementUntested" :: Text)]
    KindPending k -> object ["key" .= k, "kind" .= ("kindPending" :: Text)]
    KindUndeclared k -> object ["key" .= k, "kind" .= ("kindUndeclared" :: Text)]
    VerdictUnknown k w -> object ["key" .= k, "kind" .= ("verdictUnknown" :: Text), "word" .= w]
    Exempt what pat revisit reason -> object ["kind" .= ("exempt" :: Text), "pattern" .= pat, "reason" .= reason, "revisit" .= revisit, "what" .= what]
    ExemptionExpired pat revisit current -> object ["current" .= current, "kind" .= ("exemptionExpired" :: Text), "pattern" .= pat, "revisit" .= revisit]
    CanonVersionMismatch declared running -> object ["declared" .= declared, "kind" .= ("canonVersionMismatch" :: Text), "running" .= running]
    BlockUndeclared path line -> object ["kind" .= ("blockUndeclared" :: Text), "line" .= line, "path" .= path]
    BlockDoesNotDefine path line name -> object ["kind" .= ("blockDoesNotDefine" :: Text), "line" .= line, "name" .= name, "path" .= path]
    BlockCarriesComment path line -> object ["kind" .= ("blockCarriesComment" :: Text), "line" .= line, "path" .= path]
    BlockLanguageUnknown path line language -> object ["kind" .= ("blockLanguageUnknown" :: Text), "language" .= language, "line" .= line, "path" .= path]
    TangledStale path -> object ["kind" .= ("tangledStale" :: Text), "path" .= path]
    FrontMatterMissing path -> object ["kind" .= ("frontMatterMissing" :: Text), "path" .= path]
    DocKindInvalid path k -> object ["docKind" .= k, "kind" .= ("docKindInvalid" :: Text), "path" .= path]
    DocQuadrantMismatch path k -> object ["docKind" .= k, "kind" .= ("docQuadrantMismatch" :: Text), "path" .= path]
    DocIdInvalid path i -> object ["id" .= i, "kind" .= ("docIdInvalid" :: Text), "path" .= path]
    DocIdDuplicate i a b -> object ["id" .= i, "kind" .= ("docIdDuplicate" :: Text), "path" .= a, "second" .= b]
    RoundTripDiffers path line column expected got -> object ["column" .= column, "expected" .= expected, "got" .= got, "kind" .= ("roundTripDiffers" :: Text), "line" .= line, "path" .= path]
    RoundTripNoTree path message -> object ["kind" .= ("roundTripNoTree" :: Text), "message" .= message, "path" .= path]
    NotCanonicalForm path -> object ["kind" .= ("notCanonicalForm" :: Text), "path" .= path]
    CanonicalFormRefused path why -> object ["kind" .= ("canonicalFormRefused" :: Text), "path" .= path, "why" .= why]
    VideoKeyNotVideo path k -> object ["key" .= k, "kind" .= ("videoKeyNotVideo" :: Text), "path" .= path]

instance FromJSON Finding where
  parseJSON = withObject "Finding" $ \o -> do
    kind <- o .: "kind"
    case (kind :: Text) of
      "unresolvedReference" -> UnresolvedReference <$> o .: "decision" <*> o .: "where" <*> o .: "key"
      "danglingDecision" -> DanglingDecision <$> o .: "decision" <*> o .: "where" <*> o .: "unit"
      "missingCanonicalComment" -> MissingCanonicalComment <$> o .: "unit" <*> o .: "where"
      "unresolvedLedgerReference" -> UnresolvedLedgerReference <$> o .: "path" <*> o .: "span" <*> o .: "key" <*> o .:? "near"
      "orphanDocComment" -> OrphanDocComment <$> o .: "path" <*> o .: "span"
      "gitUnavailable" -> GitUnavailable <$> o .: "path" <*> o .: "error"
      "uncommittedFile" -> UncommittedFile <$> o .: "path"
      "uncommittedLines" -> UncommittedLines <$> o .: "path" <*> o .: "count"
      "decisionPastRevisit" -> DecisionPastRevisit <$> o .: "key" <*> o .: "revisit" <*> o .: "current"
      "decisionUncited" -> DecisionUncited <$> o .: "key"
      "kindPending" -> KindPending <$> o .: "key"
      "kindUndeclared" -> KindUndeclared <$> o .: "key"
      "verdictUnknown" -> VerdictUnknown <$> o .: "key" <*> o .: "word"
      "exempt" -> Exempt <$> o .: "what" <*> o .: "pattern" <*> o .: "revisit" <*> o .: "reason"
      "exemptionExpired" -> ExemptionExpired <$> o .: "pattern" <*> o .: "revisit" <*> o .: "current"
      "canonVersionMismatch" -> CanonVersionMismatch <$> o .: "declared" <*> o .: "running"
      "blockUndeclared" -> BlockUndeclared <$> o .: "path" <*> o .: "line"
      "blockDoesNotDefine" -> BlockDoesNotDefine <$> o .: "path" <*> o .: "line" <*> o .: "name"
      "blockCarriesComment" -> BlockCarriesComment <$> o .: "path" <*> o .: "line"
      "blockLanguageUnknown" -> BlockLanguageUnknown <$> o .: "path" <*> o .: "line" <*> o .: "language"
      "tangledStale" -> TangledStale <$> o .: "path"
      "frontMatterMissing" -> FrontMatterMissing <$> o .: "path"
      "docKindInvalid" -> DocKindInvalid <$> o .: "path" <*> o .: "docKind"
      "docQuadrantMismatch" -> DocQuadrantMismatch <$> o .: "path" <*> o .: "docKind"
      "docIdInvalid" -> DocIdInvalid <$> o .: "path" <*> o .: "id"
      "docIdDuplicate" -> DocIdDuplicate <$> o .: "id" <*> o .: "path" <*> o .: "second"
      "roundTripDiffers" -> RoundTripDiffers <$> o .: "path" <*> o .: "line" <*> o .: "column" <*> o .: "expected" <*> o .: "got"
      "roundTripNoTree" -> RoundTripNoTree <$> o .: "path" <*> o .: "message"
      "notCanonicalForm" -> NotCanonicalForm <$> o .: "path"
      "canonicalFormRefused" -> CanonicalFormRefused <$> o .: "path" <*> o .: "why"
      "videoKeyNotVideo" -> VideoKeyNotVideo <$> o .: "path" <*> o .: "key"
      "decisionSuccessorNotDecided" -> DecisionSuccessorNotDecided <$> o .: "key" <*> o .: "by"
      "decisionCitedWhileOpen" -> DecisionCitedWhileOpen <$> o .: "decision" <*> o .: "where" <*> o .: "key"
      "decisionKeyCollision" -> DecisionKeyCollision <$> o .: "key"
      "decisionUnitMissing" -> DecisionUnitMissing <$> o .: "key" <*> o .: "unit"
      "extractionFailed" -> ExtractionFailed <$> o .: "path" <*> o .: "message"
      "licenseKeyNotLicense" -> LicenseKeyNotLicense <$> o .: "decision" <*> o .: "where" <*> o .: "key"
      "licenseTextWithoutKey" -> LicenseTextWithoutKey <$> o .: "decision" <*> o .: "where"
      "commentPending" -> CommentPending <$> o .: "decision" <*> o .: "where"
      "commentStale" -> CommentStale <$> o .: "decision" <*> o .: "where"
      "commentBad" -> CommentBad <$> o .: "decision" <*> o .: "where" <*> o .:? "note"
      "commentDeferred" -> CommentDeferred <$> o .: "decision" <*> o .: "where" <*> o .: "revisit"
      "commentDeferredPastRevisit" -> CommentDeferredPastRevisit <$> o .: "decision" <*> o .: "where" <*> o .: "revisit" <*> o .: "current"
      "verdictWithoutRevisit" -> VerdictWithoutRevisit <$> o .: "decision" <*> o .: "where"
      "verdictOrphan" -> VerdictOrphan <$> o .: "key"
      "verdictUncommitted" -> VerdictUncommitted <$> o .: "key"
      "materialPending" -> MaterialPending <$> o .: "key"
      "materialStale" -> MaterialStale <$> o .: "key"
      "materialBad" -> MaterialBad <$> o .: "key" <*> o .:? "note"
      "materialDeferred" -> MaterialDeferred <$> o .: "key" <*> o .: "revisit"
      "materialDeferredPastRevisit" -> MaterialDeferredPastRevisit <$> o .: "key" <*> o .: "revisit" <*> o .: "current"
      "materialWithoutRevisit" -> MaterialWithoutRevisit <$> o .: "key"
      "testWithoutRequirement" -> TestWithoutRequirement <$> o .: "unit" <*> o .: "where"
      "requirementUntested" -> RequirementUntested <$> o .: "key"
      _ -> fail ("unknown finding kind: " ++ T.unpack kind)

-- | Whether a finding is material still owed a verdict, which is what the check counts when it
-- calls the report invalid; a tool built on canon counts with this, so its count is canon's.
-- ref:dec/canon-lockstep
findingPending :: Finding -> Bool
findingPending f = case f of
  CommentPending {} -> True
  CommentStale {} -> True
  MaterialPending _ -> True
  MaterialStale _ -> True
  KindPending _ -> True
  _ -> False

-- | The vetting row a finding is about, if it is about one, so a tool can show each row with the
-- finding canon raised on it. ref:dec/canon-lockstep
findingKey :: Finding -> Maybe VettingKey
findingKey f = case f of
  CommentPending d _ -> Just (CommentKey d)
  CommentStale d _ -> Just (CommentKey d)
  CommentBad d _ _ -> Just (CommentKey d)
  CommentDeferred d _ _ -> Just (CommentKey d)
  CommentDeferredPastRevisit d _ _ _ -> Just (CommentKey d)
  VerdictWithoutRevisit d _ -> Just (CommentKey d)
  VerdictOrphan k -> Just k
  VerdictUncommitted k -> Just k
  MaterialPending k -> Just k
  MaterialStale k -> Just k
  MaterialBad k _ -> Just k
  MaterialDeferred k _ -> Just k
  MaterialDeferredPastRevisit k _ _ -> Just k
  MaterialWithoutRevisit k -> Just k
  KindPending k -> Just k
  KindUndeclared k -> Just k
  VerdictUnknown k _ -> Just k
  _ -> Nothing

-- | The file a finding is about and the lines it covers, when it is about one: the lines are
-- absent for a finding about a whole file. A finding about the project, a ledger or a registry
-- entry, or a verdict row has no location. A diff scopes findings by it. ref:dec/check-diff-scope
findingLocation :: Finding -> Maybe (FilePath, Maybe (Int, Int))
findingLocation f = case f of
  UnresolvedReference _ w _ -> at w
  DanglingDecision _ w _ -> at w
  MissingCanonicalComment _ w -> at w
  OrphanDocComment path sp -> Just (path, Just (spanLines sp))
  UnresolvedLedgerReference path sp _ _ -> Just (path, Just (spanLines sp))
  GitUnavailable path _ -> file path
  UncommittedFile path -> file path
  UncommittedLines path _ -> file path
  DecisionCitedWhileOpen _ w _ -> at w
  ExtractionFailed path _ -> file path
  LicenseKeyNotLicense _ w _ -> at w
  LicenseTextWithoutKey _ w -> at w
  CommentPending _ w -> at w
  CommentStale _ w -> at w
  CommentBad _ w _ -> at w
  CommentDeferred _ w _ -> at w
  CommentDeferredPastRevisit _ w _ _ -> at w
  VerdictWithoutRevisit _ w -> at w
  TestWithoutRequirement _ w -> at w
  BlockUndeclared path line -> Just (path, Just (line, line))
  BlockDoesNotDefine path line _ -> Just (path, Just (line, line))
  BlockCarriesComment path line -> Just (path, Just (line, line))
  BlockLanguageUnknown path line _ -> Just (path, Just (line, line))
  TangledStale path -> file path
  FrontMatterMissing path -> file path
  DocKindInvalid path _ -> file path
  DocQuadrantMismatch path _ -> file path
  DocIdInvalid path _ -> file path
  DocIdDuplicate _ path _ -> file path
  VideoKeyNotVideo path _ -> file path
  RoundTripDiffers path _ _ _ _ -> file path
  RoundTripNoTree path _ -> file path
  NotCanonicalForm path -> file path
  CanonicalFormRefused path _ -> file path
  _ -> Nothing
  where
    at w = Just (wherePath w, Just (spanLines (whereSpan w)))
    file path = Just (path, Nothing)
    spanLines (Span (Position from _) (Position to _)) = (from, max from to)
