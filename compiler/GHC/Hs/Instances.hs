{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- This module contains exclusively Data instances, which are going to be slow
-- no matter what we do. Furthermore, they are incredibly slow to compile with
-- optimisation (see #9557). Consequently we compile this with -O0.
-- See #18254.
--
-- -O0 implies -fignore-interface-pragmas. Switch that off again: with --make, an
-- interface which this module is the first to load would otherwise lack its
-- unfoldings for all other modules, too. See Note [Interface pragmas in make mode]
-- in hadrian/src/Settings.hs.
{-# OPTIONS_GHC -O0 -fno-ignore-interface-pragmas #-}

module GHC.Hs.Instances where

-- This module defines the Data instances for the hsSyn AST.

-- It happens here to avoid massive constraint types on the AST with concomitant
-- slow GHC bootstrap times.

-- UndecidableInstances ?

{- Note [Data.Data instances for GHC AST Types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We give all of the frontend types and their instantiations (HsSyn) and
some other types Data.Data instances. There are two main motivations to
do so:

* For users of the GHC API it allows to write Generic code over the GHC AST.
* GHC itself has a few uses of these as well:
    * In the showAstData, showAstDataFull helpers to print a representation of
      the actual AST using it's constructors rather than just user facing pretty printing.
    * It's used to some degree for HIE file generation in the ToHIE instances.
    * TH serialization uses it for serialization of Annotations (GHC.Serialized)
    * Some of the dump flags use showAstData to produce the actual dump output.
-}

import Data.Data hiding ( Fixity )

import GHC.Prelude
import GHC.Hs.Extension
import GHC.Hs.Binds
import GHC.Hs.Decls
import GHC.Hs.Expr
import GHC.Hs.Lit
import GHC.Hs.Type
import GHC.Hs.Pat
import GHC.Hs.ImpExp
import GHC.Parser.Annotation
import GHC.Types.Name.Reader (WithUserRdr(..) )
import GHC.Types.InlinePragma (ActivationGhc)
import GHC.Utils.Misc (abstractConstr)
import GHC.Data.BooleanFormula (BooleanFormula(..))
import Language.Haskell.Syntax.Decls
import Language.Haskell.Syntax.Decls.Foreign (CType(..), Header(..))
import Language.Haskell.Syntax.Decls.Overlap (OverlapMode(..))
import Language.Haskell.Syntax.Extension (Anno)
import Language.Haskell.Syntax.Binds.InlinePragma (ActivationX(..), InlinePragma(..))
import GHC.Tc.Types.ErrCtxt

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs-----------------------------------------

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Binds ----------------------------------

-- deriving instance (DataIdLR pL pR) => Data (HsLocalBindsLR pL pR)
deriving instance Data (HsLocalBindsLR GhcPs GhcPs)
deriving instance Data (HsLocalBindsLR GhcPs GhcRn)
deriving instance Data (HsLocalBindsLR GhcRn GhcRn)
deriving instance Data (HsLocalBindsLR GhcTc GhcTc)

-- deriving instance (DataIdLR pL pR) => Data (HsValBindsLR pL pR)
deriving instance Data (HsValBindsLR GhcPs GhcPs)
deriving instance Data (HsValBindsLR GhcPs GhcRn)
deriving instance Data (HsValBindsLR GhcRn GhcRn)
deriving instance Data (HsValBindsLR GhcTc GhcTc)

deriving instance Data (ValBind GhcPs GhcPs)
deriving instance Data (ValBind GhcPs GhcRn)
deriving instance Data (ValBind GhcRn GhcRn)
deriving instance Data (ValBind GhcTc GhcTc)

-- deriving instance (DataIdLR pL pL) => Data (NHsValBindsLR pL)
deriving instance Data (HsValBindGroups 'Parsed)
deriving instance Data (HsValBindGroups 'Renamed)
deriving instance Data (HsValBindGroups 'Typechecked)

-- deriving instance (DataIdLR pL pR) => Data (HsBindLR pL pR)
deriving instance Data (HsBindLR GhcPs GhcPs)
deriving instance Data (HsBindLR GhcPs GhcRn)
deriving instance Data (HsBindLR GhcRn GhcRn)
deriving instance Data (HsBindLR GhcTc GhcTc)

deriving instance Data XPatBindTc

deriving instance Data AbsBinds

deriving instance Data ABExport

-- deriving instance DataId p => Data (RecordPatSynField p)
deriving instance Data (RecordPatSynField GhcPs)
deriving instance Data (RecordPatSynField GhcRn)
deriving instance Data (RecordPatSynField GhcTc)

-- deriving instance (DataIdLR pL pR) => Data (PatSynBind pL pR)
deriving instance Data (PatSynBind GhcPs GhcPs)
deriving instance Data (PatSynBind GhcPs GhcRn)
deriving instance Data (PatSynBind GhcRn GhcRn)
deriving instance Data (PatSynBind GhcTc GhcTc)

-- deriving instance (DataIdLR p p)   => Data (HsIPBinds p)
deriving instance Data (HsIPBinds GhcPs)
deriving instance Data (HsIPBinds GhcRn)
deriving instance Data (HsIPBinds GhcTc)

-- deriving instance (DataIdLR p p)   => Data (IPBind p)
deriving instance Data (IPBind GhcPs)
deriving instance Data (IPBind GhcRn)
deriving instance Data (IPBind GhcTc)

-- deriving instance (DataIdLR p p)   => Data (Sig p)
deriving instance Data (Sig GhcPs)
deriving instance Data (Sig GhcRn)
deriving instance Data (Sig GhcTc)

-- deriving instance (DataId p)       => Data (FixitySig p)
deriving instance Data (FixitySig GhcPs)
deriving instance Data (FixitySig GhcRn)
deriving instance Data (FixitySig GhcTc)

-- deriving instance (DataId p)       => Data (StandaloneKindSig p)
deriving instance Data (StandaloneKindSig GhcPs)
deriving instance Data (StandaloneKindSig GhcRn)
deriving instance Data (StandaloneKindSig GhcTc)

-- deriving instance (DataIdLR p p)   => Data (HsPatSynDir p)
deriving instance Data (HsPatSynDir GhcPs)
deriving instance Data (HsPatSynDir GhcRn)
deriving instance Data (HsPatSynDir GhcTc)

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Decls ----------------------------------

-- deriving instance (DataIdLR p p) => Data (HsDecl p)
deriving instance Data (HsDecl GhcPs)
deriving instance Data (HsDecl GhcRn)
deriving instance Data (HsDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsGroup p)
deriving instance Data (HsGroup GhcPs)
deriving instance Data (HsGroup GhcRn)
deriving instance Data (HsGroup GhcTc)

-- deriving instance (DataIdLR p p) => Data (SpliceDecl p)
deriving instance Data (SpliceDecl GhcPs)
deriving instance Data (SpliceDecl GhcRn)
deriving instance Data (SpliceDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (TyClDecl p)
deriving instance Data (TyClDecl GhcPs)
deriving instance Data (TyClDecl GhcRn)
deriving instance Data (TyClDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (FunDep p)
deriving instance Data (FunDep GhcPs)
deriving instance Data (FunDep GhcRn)
deriving instance Data (FunDep GhcTc)

-- deriving instance (DataIdLR p p) => Data (TyClGroup p)
deriving instance Data (TyClGroup GhcPs)
deriving instance Data (TyClGroup GhcRn)
deriving instance Data (TyClGroup GhcTc)

deriving instance Data (HsNestedGroup GhcPs)
deriving instance Data (HsNestedGroup GhcRn)
deriving instance Data (HsNestedGroup GhcTc)

-- deriving instance (DataIdLR p p) => Data (FamilyResultSig p)
deriving instance Data (FamilyResultSig GhcPs)
deriving instance Data (FamilyResultSig GhcRn)
deriving instance Data (FamilyResultSig GhcTc)

-- deriving instance (DataIdLR p p) => Data (FamilyDecl p)
deriving instance Data (FamilyDecl GhcPs)
deriving instance Data (FamilyDecl GhcRn)
deriving instance Data (FamilyDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (InjectivityAnn p)
deriving instance Data (InjectivityAnn GhcPs)
deriving instance Data (InjectivityAnn GhcRn)
deriving instance Data (InjectivityAnn GhcTc)

-- deriving instance (DataIdLR p p) => Data (FamilyInfo p)
deriving instance Data (FamilyInfo GhcPs)
deriving instance Data (FamilyInfo GhcRn)
deriving instance Data (FamilyInfo GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsDataDefn p)
deriving instance Data (HsDataDefn GhcPs)
deriving instance Data (HsDataDefn GhcRn)
deriving instance Data (HsDataDefn GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsDerivingClause p)
deriving instance Data (HsDerivingClause GhcPs)
deriving instance Data (HsDerivingClause GhcRn)
deriving instance Data (HsDerivingClause GhcTc)

-- deriving instance DataIdLR p p => Data (DerivClauseTys p)
deriving instance Data (DerivClauseTys GhcPs)
deriving instance Data (DerivClauseTys GhcRn)
deriving instance Data (DerivClauseTys GhcTc)

-- deriving instance (DataIdLR p p) => Data (ConDecl p)
deriving instance Data (ConDecl GhcPs)
deriving instance Data (ConDecl GhcRn)
deriving instance Data (ConDecl GhcTc)

-- HsConDetails instances
deriving instance (Data arg, Data rec) => Data (HsConDetails GhcPs arg rec)
deriving instance (Data arg, Data rec) => Data (HsConDetails GhcRn arg rec)
deriving instance (Data arg, Data rec) => Data (HsConDetails GhcTc arg rec)

-- deriving instance DataIdLR p p => Data (HsConDeclGADTDetails p)
deriving instance Data (HsConDeclGADTDetails GhcPs)
deriving instance Data (HsConDeclGADTDetails GhcRn)
deriving instance Data (HsConDeclGADTDetails GhcTc)

-- deriving instance DataIdLR p p   => Data (TyFamInstDecl p)
deriving instance Data (TyFamInstDecl GhcPs)
deriving instance Data (TyFamInstDecl GhcRn)
deriving instance Data (TyFamInstDecl GhcTc)

-- deriving instance DataIdLR p p   => Data (DataFamInstDecl p)
deriving instance Data (DataFamInstDecl GhcPs)
deriving instance Data (DataFamInstDecl GhcRn)
deriving instance Data (DataFamInstDecl GhcTc)

-- deriving instance (DataIdLR p p,Data rhs)=>Data (FamEqn p rhs)
deriving instance Data rhs => Data (FamEqn GhcPs rhs)
deriving instance Data rhs => Data (FamEqn GhcRn rhs)
deriving instance Data rhs => Data (FamEqn GhcTc rhs)

-- deriving instance (DataIdLR p p) => Data (ClsInstDecl p)
deriving instance Data (ClsInstDecl GhcPs)
deriving instance Data (ClsInstDecl GhcRn)
deriving instance Data (ClsInstDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (InstDecl p)
deriving instance Data (InstDecl GhcPs)
deriving instance Data (InstDecl GhcRn)
deriving instance Data (InstDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (DerivDecl p)
deriving instance Data (DerivDecl GhcPs)
deriving instance Data (DerivDecl GhcRn)
deriving instance Data (DerivDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (DerivStrategy p)
deriving instance Data (DerivStrategy GhcPs)
deriving instance Data (DerivStrategy GhcRn)
deriving instance Data (DerivStrategy GhcTc)

-- deriving instance (DataIdLR p p) => Data (DefaultDecl p)
deriving instance Data (DefaultDecl GhcPs)
deriving instance Data (DefaultDecl GhcRn)
deriving instance Data (DefaultDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (ForeignDecl p)
deriving instance Data (ForeignDecl GhcPs)
deriving instance Data (ForeignDecl GhcRn)
deriving instance Data (ForeignDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (ForeignImport p)
deriving instance Data (ForeignImport GhcPs)
deriving instance Data (ForeignImport GhcRn)
deriving instance Data (ForeignImport GhcTc)

-- deriving instance (DataIdLR p p) => Data (ForeignExport p)
deriving instance Data (ForeignExport GhcPs)
deriving instance Data (ForeignExport GhcRn)
deriving instance Data (ForeignExport GhcTc)

-- deriving instance (DataIdLR p p) => Data (CImportSpec p)
deriving instance Data (CImportSpec GhcPs)
deriving instance Data (CImportSpec GhcRn)
deriving instance Data (CImportSpec GhcTc)

-- deriving instance (DataIdLR p p) => Data (CCallTarget p)
deriving instance Data (CCallTarget GhcPs)
deriving instance Data (CCallTarget GhcRn)
deriving instance Data (CCallTarget GhcTc)

-- deriving instance (DataIdLR p p) => Data (CType p)
deriving instance Data (CType GhcPs)
deriving instance Data (CType GhcRn)
deriving instance Data (CType GhcTc)

-- deriving instance (DataIdLR p p) => Data (Header p)
deriving instance Data (Header GhcPs)
deriving instance Data (Header GhcRn)
deriving instance Data (Header GhcTc)

-- deriving instance (DataIdLR p p) => Data (RuleDecls p)
deriving instance Data (RuleDecls GhcPs)
deriving instance Data (RuleDecls GhcRn)
deriving instance Data (RuleDecls GhcTc)

-- deriving instance (DataIdLR p p) => Data (RuleDecl p)
deriving instance Data (RuleDecl GhcPs)
deriving instance Data (RuleDecl GhcRn)
deriving instance Data (RuleDecl GhcTc)

-- deriving instance (DataIdLR p p) => Data (RuleBndr p)
deriving instance Data (RuleBndr GhcPs)
deriving instance Data (RuleBndr GhcRn)
deriving instance Data (RuleBndr GhcTc)

deriving instance Data (RuleBndrs GhcPs)
deriving instance Data (RuleBndrs GhcRn)
deriving instance Data (RuleBndrs GhcTc)

deriving instance Data TcSpecPrags
deriving instance Data TcSpecPrag

-- deriving instance (DataId p)     => Data (WarnDecls p)
deriving instance Data (WarnDecls GhcPs)
deriving instance Data (WarnDecls GhcRn)
deriving instance Data (WarnDecls GhcTc)

-- deriving instance (DataId p)     => Data (WarnDecl p)
deriving instance Data (WarnDecl GhcPs)
deriving instance Data (WarnDecl GhcRn)
deriving instance Data (WarnDecl GhcTc)

deriving instance Data (WarningTxt GhcPs)
deriving instance Data (WarningTxt GhcRn)
deriving instance Data (WarningTxt GhcTc)

deriving instance Data (InWarningCategory GhcPs)
deriving instance Data (InWarningCategory GhcRn)
deriving instance Data (InWarningCategory GhcTc)

-- deriving instance (DataIdLR p p) => Data (AnnDecl p)
deriving instance Data (AnnProvenance GhcPs)
deriving instance Data (AnnProvenance GhcRn)
deriving instance Data (AnnProvenance GhcTc)

deriving instance Data (AnnDecl GhcPs)
deriving instance Data (AnnDecl GhcRn)
deriving instance Data (AnnDecl GhcTc)

-- deriving instance (DataId p)     => Data (RoleAnnotDecl p)
deriving instance Data (RoleAnnotDecl GhcPs)
deriving instance Data (RoleAnnotDecl GhcRn)
deriving instance Data (RoleAnnotDecl GhcTc)

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Expr -----------------------------------

deriving instance Data (FieldLabelStrings GhcPs)
deriving instance Data (FieldLabelStrings GhcRn)
deriving instance Data (FieldLabelStrings GhcTc)

deriving instance Data (HsRecUpdParent GhcPs)
deriving instance Data (HsRecUpdParent GhcRn)
deriving instance Data (HsRecUpdParent GhcTc)

deriving instance Data (LHsRecUpdFields GhcPs)
deriving instance Data (LHsRecUpdFields GhcRn)
deriving instance Data (LHsRecUpdFields GhcTc)

deriving instance Data (DotFieldOcc GhcPs)
deriving instance Data (DotFieldOcc GhcRn)
deriving instance Data (DotFieldOcc GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsPragE p)
deriving instance Data (HsPragE GhcPs)
deriving instance Data (HsPragE GhcRn)
deriving instance Data (HsPragE GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsExpr p)
deriving instance Data (HsExpr GhcPs)
deriving instance Data (HsExpr GhcRn)
deriving instance Data (HsExpr GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsTupArg p)
deriving instance Data (HsTupArg GhcPs)
deriving instance Data (HsTupArg GhcRn)
deriving instance Data (HsTupArg GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsCmd p)
deriving instance Data (HsCmd GhcPs)
deriving instance Data (HsCmd GhcRn)
deriving instance Data (HsCmd GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsCmdTop p)
deriving instance Data (HsCmdTop GhcPs)
deriving instance Data (HsCmdTop GhcRn)
deriving instance Data (HsCmdTop GhcTc)

-- deriving instance (DataIdLR p p,Data body) => Data (MatchGroup p body)
deriving instance Data (MatchGroup GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (MatchGroup GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (MatchGroup GhcTc (LocatedA (HsExpr GhcTc)))
deriving instance Data (MatchGroup GhcPs (LocatedA (HsCmd GhcPs)))
deriving instance Data (MatchGroup GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (MatchGroup GhcTc (LocatedA (HsCmd GhcTc)))

-- deriving instance (DataIdLR p p,Data body) => Data (Match      p body)
deriving instance Data (Match      GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (Match      GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (Match      GhcTc (LocatedA (HsExpr GhcTc)))
deriving instance Data (Match      GhcPs (LocatedA (HsCmd GhcPs)))
deriving instance Data (Match      GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (Match      GhcTc (LocatedA (HsCmd GhcTc)))

-- deriving instance (DataIdLR p p,Data body) => Data (GRHSs      p body)
deriving instance Data (GRHSs     GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (GRHSs     GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (GRHSs     GhcTc (LocatedA (HsExpr GhcTc)))
deriving instance Data (GRHSs     GhcPs (LocatedA (HsCmd GhcPs)))
deriving instance Data (GRHSs     GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (GRHSs     GhcTc (LocatedA (HsCmd GhcTc)))

-- deriving instance (DataIdLR p p,Data body) => Data (GRHS       p body)
deriving instance Data (GRHS     GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (GRHS     GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (GRHS     GhcTc (LocatedA (HsExpr GhcTc)))
deriving instance Data (GRHS     GhcPs (LocatedA (HsCmd GhcPs)))
deriving instance Data (GRHS     GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (GRHS     GhcTc (LocatedA (HsCmd GhcTc)))

-- deriving instance (DataIdLR p p,Data body) => Data (StmtLR   p p body)
deriving instance Data (StmtLR   GhcPs GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (StmtLR   GhcPs GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (StmtLR   GhcRn GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (StmtLR   GhcTc GhcTc (LocatedA (HsExpr GhcTc)))
deriving instance Data (StmtLR   GhcPs GhcPs (LocatedA (HsCmd GhcPs)))
deriving instance Data (StmtLR   GhcPs GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (StmtLR   GhcRn GhcRn (LocatedA (HsCmd GhcRn)))
deriving instance Data (StmtLR   GhcTc GhcTc (LocatedA (HsCmd GhcTc)))

deriving instance Data RecStmtTc

-- deriving instance (DataIdLR p p) => Data (ParStmtBlock p p)
deriving instance Data (ParStmtBlock GhcPs GhcPs)
deriving instance Data (ParStmtBlock GhcPs GhcRn)
deriving instance Data (ParStmtBlock GhcRn GhcRn)
deriving instance Data (ParStmtBlock GhcTc GhcTc)

-- deriving instance (DataIdLR p p) => Data (ApplicativeStmt p p)
deriving instance Data (ApplicativeStmt GhcPs GhcPs)
deriving instance Data (ApplicativeStmt GhcPs GhcRn)
deriving instance Data (ApplicativeStmt GhcPs GhcTc)
deriving instance Data (ApplicativeStmt GhcRn GhcPs)
deriving instance Data (ApplicativeStmt GhcRn GhcRn)
deriving instance Data (ApplicativeStmt GhcRn GhcTc)
deriving instance Data (ApplicativeStmt GhcTc GhcPs)
deriving instance Data (ApplicativeStmt GhcTc GhcRn)
deriving instance Data (ApplicativeStmt GhcTc GhcTc)

-- deriving instance (DataIdLR p p) => Data (ApplicativeArg p)
deriving instance Data (ApplicativeArg GhcPs)
deriving instance Data (ApplicativeArg GhcRn)
deriving instance Data (ApplicativeArg GhcTc)

deriving instance Data HsArrowMatchContext

deriving instance Data fn => Data (HsStmtContext fn)
deriving instance Data fn => Data (HsMatchContext fn)

-- deriving instance (DataIdLR p p) => Data (HsUntypedSplice p)
deriving instance Data (HsUntypedSplice GhcPs)
deriving instance Data (HsUntypedSplice GhcRn)
deriving instance Data (HsUntypedSplice GhcTc)

deriving instance Data (HsTypedSplice GhcPs)
deriving instance Data (HsTypedSplice GhcRn)
deriving instance Data (HsTypedSplice GhcTc)

deriving instance Data HsImplicitLiftSplice
deriving instance Data HsUserSpliceExt
deriving instance Data HsQuasiQuoteExt

deriving instance Data a => Data (HsUntypedSpliceResult a)
deriving instance Data HsTypedSpliceResult

-- deriving instance (DataIdLR p p) => Data (HsQuote p)
deriving instance Data (HsQuote GhcPs)
deriving instance Data (HsQuote GhcRn)
deriving instance Data (HsQuote GhcTc)

deriving instance Data HsBracketTc

-- deriving instance (DataIdLR p p) => Data (ArithSeqInfo p)
deriving instance Data (ArithSeqInfo GhcPs)
deriving instance Data (ArithSeqInfo GhcRn)
deriving instance Data (ArithSeqInfo GhcTc)

deriving instance Data CmdTopTc
deriving instance Data PendingRnSplice
deriving instance Data PendingTcSplice
deriving instance Data SyntaxExprRn
deriving instance Data SyntaxExprTc

deriving instance Data XBindStmtRn
deriving instance Data XBindStmtTc

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Lit ------------------------------------

-- deriving instance (DataId p) => Data (HsLit p)
deriving instance Data (HsLit GhcPs)
deriving instance Data (HsLit GhcRn)

deriving instance Data HsLitTc
deriving instance Data (HsLit GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsOverLit p)
deriving instance Data (HsOverLit GhcPs)
deriving instance Data (HsOverLit GhcRn)
deriving instance Data (HsOverLit GhcTc)

deriving instance Data (OverLitVal GhcPs)
deriving instance Data (OverLitVal GhcRn)
deriving instance Data (OverLitVal GhcTc)

deriving instance Data OverLitRn
deriving instance Data OverLitTc

deriving instance Data (HsQualLit GhcPs)
deriving instance Data (HsQualLit GhcRn)
deriving instance Data (HsQualLit GhcTc)

deriving instance Data (QualLitVal GhcPs)
deriving instance Data (QualLitVal GhcRn)
deriving instance Data (QualLitVal GhcTc)

deriving instance Data (FractionalLit GhcPs)
deriving instance Data (FractionalLit GhcRn)
deriving instance Data (FractionalLit GhcTc)

deriving instance Data (IntegralLit GhcPs)
deriving instance Data (IntegralLit GhcRn)
deriving instance Data (IntegralLit GhcTc)

deriving instance Data (StringLiteral GhcPs)
deriving instance Data (StringLiteral GhcRn)
deriving instance Data (StringLiteral GhcTc)

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Pat ------------------------------------

-- deriving instance (DataIdLR p p) => Data (Pat p)
deriving instance Data (Pat GhcPs)
deriving instance Data (Pat GhcRn)
deriving instance Data (Pat GhcTc)

deriving instance Data ConPatTc

deriving instance (Data a, Data b) => Data (HsFieldBind a b)

deriving instance (Data body) => Data (HsRecFields GhcPs body)
deriving instance (Data body) => Data (HsRecFields GhcRn body)
deriving instance (Data body) => Data (HsRecFields GhcTc body)

-- ---------------------------------------------------------------------
-- Data derivations from GHC.Hs.Type ----------------------------------

-- deriving instance Data (HsModifierOf ty p)
deriving instance Data ModifierPrintsAs
deriving instance Data (HsModifierOf (LocatedA (HsType GhcPs)) GhcPs)
deriving instance Data (HsModifierOf (LocatedA (HsType GhcRn)) GhcRn)
deriving instance Data (HsModifierOf (LocatedA (HsType GhcRn)) GhcTc)
deriving instance Data (HsModifierOf (LocatedA (HsExpr GhcPs)) GhcPs)
deriving instance Data (HsModifierOf (LocatedA (HsExpr GhcRn)) GhcRn)
deriving instance Data (HsModifierOf (LocatedA (HsExpr GhcTc)) GhcTc)

-- deriving instance Data (HsContext p)
deriving instance Data (HsContextDetails GhcPs (LocatedA (HsType GhcPs)))
deriving instance Data (HsContextDetails GhcRn (LocatedA (HsType GhcRn)))
deriving instance Data (HsContextDetails GhcTc (LocatedA (HsType GhcTc)))

deriving instance Data (HsContextDetails GhcPs (LocatedA (HsExpr GhcPs)))
deriving instance Data (HsContextDetails GhcRn (LocatedA (HsExpr GhcRn)))
deriving instance Data (HsContextDetails GhcTc (LocatedA (HsExpr GhcTc)))

-- deriving instance Data (HsBndrVis p)
deriving instance Data (HsBndrVis GhcPs)
deriving instance Data (HsBndrVis GhcRn)
deriving instance Data (HsBndrVis GhcTc)

-- deriving instance (DataIdLR p p) => Data (LHsQTyVars p)
deriving instance Data (LHsQTyVars GhcPs)
deriving instance Data (LHsQTyVars GhcRn)
deriving instance Data (LHsQTyVars GhcTc)

-- deriving instance (Data flag, DataIdLR p p) => Data (HsOuterTyVarBndrs p)
deriving instance Data flag => Data (HsOuterTyVarBndrs flag GhcPs)
deriving instance Data flag => Data (HsOuterTyVarBndrs flag GhcRn)
deriving instance Data flag => Data (HsOuterTyVarBndrs flag GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsSigType p)
deriving instance Data (HsSigType GhcPs)
deriving instance Data (HsSigType GhcRn)
deriving instance Data (HsSigType GhcTc)

-- deriving instance (DataIdLR p p, Data thing) =>Data (HsWildCardBndrs p thing)
deriving instance (Data thing) => Data (HsWildCardBndrs GhcPs thing)
deriving instance (Data thing) => Data (HsWildCardBndrs GhcRn thing)
deriving instance (Data thing) => Data (HsWildCardBndrs GhcTc thing)

-- deriving instance (DataIdLR p p) => Data (HsPatSigType p)
deriving instance Data (HsPatSigType GhcPs)
deriving instance Data (HsPatSigType GhcRn)
deriving instance Data (HsPatSigType GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsTyPat p)
deriving instance Data (HsTyPat GhcPs)
deriving instance Data (HsTyPat GhcRn)
deriving instance Data (HsTyPat GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsForAllTelescope p)
deriving instance Data (HsForAllTelescope GhcPs)
deriving instance Data (HsForAllTelescope GhcRn)
deriving instance Data (HsForAllTelescope GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsGadtTelescope p)
deriving instance Data (HsGadtTelescope GhcPs)
deriving instance Data (HsGadtTelescope GhcRn)
deriving instance Data (HsGadtTelescope GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsTyVarBndr p)
deriving instance (Data flag) => Data (HsTyVarBndr flag GhcPs)
deriving instance (Data flag) => Data (HsTyVarBndr flag GhcRn)
deriving instance (Data flag) => Data (HsTyVarBndr flag GhcTc)

-- deriving instance Data (HsBndrVar p)
deriving instance Data (HsBndrVar GhcPs)
deriving instance Data (HsBndrVar GhcRn)
deriving instance Data (HsBndrVar GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsBndrKind p)
deriving instance Data (HsBndrKind GhcPs)
deriving instance Data (HsBndrKind GhcRn)
deriving instance Data (HsBndrKind GhcTc)

-- deriving instance (DataIdLR p p) => Data (HsType p)
deriving instance Data (HsType GhcPs)
deriving instance Data (HsType GhcRn)
deriving instance Data (HsType GhcTc)

deriving instance Data HsTypeGhcPsExt

-- deriving instance (DataIdLR p p) => Data (HsFunArr p)
deriving instance Data (HsFunArr GhcPs)
deriving instance Data (HsFunArr GhcRn)
deriving instance Data (HsFunArr GhcTc)

-- deriving instance (Data mult, DataIdLR p p) => Data (HsModifiedFunArrOf mult p)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsType GhcPs)) GhcPs)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsType GhcRn)) GhcRn)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsType GhcRn)) GhcTc)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsExpr GhcPs)) GhcPs)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsExpr GhcRn)) GhcRn)
deriving instance Data (HsModifiedFunArrOf (LocatedA (HsExpr GhcTc)) GhcTc)

-- deriving instance (Data a, Data b) => Data (HsArg p a b)
deriving instance (Data a, Data b) => Data (HsArg GhcPs a b)
deriving instance (Data a, Data b) => Data (HsArg GhcRn a b)
deriving instance (Data a, Data b) => Data (HsArg GhcTc a b)

-- deriving instance (DataIdLR p p) => Data (HsConDeclRecField p)
deriving instance Data (HsConDeclRecField GhcPs)
deriving instance Data (HsConDeclRecField GhcRn)
deriving instance Data (HsConDeclRecField GhcTc)

-- deriving instance (DataIdLR p p, Typeable on) => Data (HsConDeclField on p)
deriving instance Data (HsConDeclField GhcPs)
deriving instance Data (HsConDeclField GhcRn)
deriving instance Data (HsConDeclField GhcTc)

-- deriving instance (DataId p)     => Data (FieldOcc p)
deriving instance Data (FieldOcc GhcPs)
deriving instance Data (FieldOcc GhcRn)
deriving instance Data (FieldOcc GhcTc)

-- deriving instance (DataId name) => Data (ImportDecl name)
deriving instance Data (ImportDecl GhcPs)
deriving instance Data (ImportDecl GhcRn)
deriving instance Data (ImportDecl GhcTc)

-- deriving instance Data (IEThingAllExt p)
deriving instance Data (IEThingAllExt GhcPs)
deriving instance Data (IEThingAllExt GhcRn)
deriving instance Data (IEThingAllExt GhcTc)

-- deriving instance Eq (IEThingAllExt p)
deriving instance Eq (IEThingAllExt GhcPs)
deriving instance Eq (IEThingAllExt GhcRn)
deriving instance Eq (IEThingAllExt GhcTc)

-- deriving instance Data (IEWholeNamespaceExt p)
deriving instance Data (IEWholeNamespaceExt GhcPs)
deriving instance Data (IEWholeNamespaceExt GhcRn)
deriving instance Data (IEWholeNamespaceExt GhcTc)

-- deriving instance Eq (IEWholeNamespaceExt p)
deriving instance Eq (IEWholeNamespaceExt GhcPs)
deriving instance Eq (IEWholeNamespaceExt GhcRn)
deriving instance Eq (IEWholeNamespaceExt GhcTc)

-- deriving instance (DataId name)             => Data (IE name)
deriving instance Data (IE GhcPs)
deriving instance Data (IE GhcRn)
deriving instance Data (IE GhcTc)

-- deriving instance (Eq name, Eq (IdP name)) => Eq (IE name)
deriving instance Eq (IE GhcPs)
deriving instance Eq (IE GhcRn)
deriving instance Eq (IE GhcTc)

-- ---------------------------------------------------------------------
instance Data HsCtxt where
  gunfold _ _ _ = error "no gunfold for HsCtxt"
  gfoldl _ k z = k z
  toConstr _ = abstractConstr "HsCtxt"
  dataTypeOf = error "no dataTypeOf for HsCtxt"

deriving instance Data XXExprGhcRn

deriving instance Data (HsExpansion GhcRn)
deriving instance Data (HsExpansion GhcTc)

deriving instance Data a => Data (WithUserRdr a)

-- -------------------------------
--------------------------------------
deriving instance Data XXExprGhcTc
deriving instance Data XXPatGhcTc

-- ---------------------------------------------------------------------

deriving instance Data XViaStrategyPs

-- ---------------------------------------------------------------------

deriving instance (Typeable p, Data (Anno (IdGhcP p)), Data (IdGhcP p)) => Data (BooleanFormula (GhcPass p))
---------------------------------------------------------------------

deriving instance Data ActivationGhc

-- deriving instance Data (InlinePragma p)
deriving instance Data (InlinePragma GhcPs)
deriving instance Data (InlinePragma GhcRn)
deriving instance Data (InlinePragma GhcTc)

-- deriving instance Data (OverlapMode p)
deriving instance Data (OverlapMode GhcPs)
deriving instance Data (OverlapMode GhcRn)
deriving instance Data (OverlapMode GhcTc)
