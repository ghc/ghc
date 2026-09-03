{-# LANGUAGE BangPatterns         #-}
{-# LANGUAGE BlockArguments       #-}
{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE DeriveDataTypeable   #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE FlexibleInstances    #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase           #-}
{-# LANGUAGE MultiWayIf           #-}
{-# LANGUAGE NamedFieldPuns       #-}
{-# LANGUAGE RankNTypes           #-}
{-# LANGUAGE RecordWildCards      #-}
{-# LANGUAGE ScopedTypeVariables  #-}
{-# LANGUAGE StandaloneDeriving   #-}
{-# LANGUAGE TupleSections        #-}
{-# LANGUAGE TypeApplications     #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE TypeOperators        #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE ViewPatterns         #-}
{-# LANGUAGE UndecidableInstances #-} -- For the (StmtLR GhcPs GhcPs (LocatedA (body GhcPs))) ExactPrint instance
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-incomplete-record-updates #-}

-- We switch off specialisation in this module. Otherwise we get lots of functions
-- specialised on lots of (GHC syntax tree) data types.  Compilation time allocation
-- (at least with -fpolymorphic-specialisation; see !15058) blows up from 17G to 108G.
-- Bad! ExactPrint is not a performance-critical module so it's not worth taking the
-- largely-fruitless hit in compile time.
{-# OPTIONS_GHC -fno-specialise #-}

module ExactPrint
  (
    ExactPrint(..)
  , exactPrint
  , exactPrintWithOptions
  , makeDeltaAst

  -- * Configuration
  , EPOptions(epTokenPrint, epWhitespacePrint)
  , stringOptions
  , epOptions
  , deltaOptions
  ) where

import GHC
import GHC.Base (NonEmpty(..))
import qualified GHC.Data.BooleanFormula as BF
import GHC.Data.FastString
import qualified GHC.Data.Strict as Strict
import GHC.Hs.Decls.Overlap (OverlapMode(..))
import GHC.Hs.Type () -- Required for HsConDetails type-family instances
import GHC.TypeLits
import GHC.Types.ForeignCall
import GHC.Types.InlinePragma (ActivationGhc, inlinePragmaActivation, inlinePragmaSource)
import GHC.Types.Name.Reader
import GHC.Types.PkgQual
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Types.Var
import GHC.Utils.Misc
import GHC.Utils.Outputable hiding ( (<>) )
import GHC.Utils.Panic

import Language.Haskell.Syntax.Binds.InlinePragma
  (ActivationX(ActiveAfter, ActiveBefore, NeverActive))
import Language.Haskell.Syntax.Text
import Language.Haskell.Syntax.Module.Name

import Control.Monad (forM, when, unless)
import Control.Monad.Identity (Identity(..))
import qualified Control.Monad.Reader as Reader
import Control.Monad.RWS (MonadReader, RWST, evalRWST, tell, modify, get, gets, ask)
import Control.Monad.Trans (lift)
import Data.Data ( Data )
import Data.Dynamic
import Data.Foldable
import Data.Functor.Const
import Data.Typeable
import Data.List ( partition, sort )
import qualified Data.List.NonEmpty as NE
import Data.Maybe ( isJust, isNothing, fromMaybe )
import Data.Void

import Utils
import Types

-- ---------------------------------------------------------------------

exactPrint :: ExactPrint ast => ast -> String
exactPrint ast = snd $ runIdentity (runEP stringOptions (markAnnotated ast))

-- | The additional option to specify the printing configuration.
exactPrintWithOptions :: (ExactPrint ast, Monoid b, Monad m)
                      => EPOptions m b
                      -> ast
                      -> m (ast, b)
exactPrintWithOptions r ast =
    runEP r (markAnnotated ast)

-- | Transform concrete annotations into relative annotations.
-- This should be unnecessary from GHC 9.10
makeDeltaAst :: ExactPrint ast => ast -> ast
makeDeltaAst ast = fst $ runIdentity (runEP deltaOptions (markAnnotated ast))

------------------------------------------------------

type EP w m a = RWST (EPOptions m w) (EPWriter w) EPState m a

runEP :: (Monad m)
      => EPOptions m w
      -> EP w m a -> m (a, w)
runEP epReader action = do
  (ast, w) <- evalRWST action epReader defaultEPState
  return (ast, output w)

-- ---------------------------------------------------------------------

defaultEPState :: EPState
defaultEPState = EPState
             { uAnchorSpan = badRealSrcSpan

             , uListLayout = []

             , pAcceptSpan = False

             , pPos        = (1,1)
             , pLayout = [LayoutFrame (LayoutStartCol 1) (Just (LayoutStartCol 1))]

             , dPriorEndPosition = (1,1)
             , dLayout = [LayoutFrame (LayoutStartCol 1) (Just (LayoutStartCol 1))]

             , epComments = []
             , epCommentsApplied = []
             , epEof = Nothing
             }


-- ---------------------------------------------------------------------
-- The EP monad and basic combinators

-- | The R part of RWS. The environment. Updated via 'local' as we
-- enter a new AST element, having a different anchor point.
data EPOptions m w = EPOptions
            { epTokenPrint :: String -> m w
            , epWhitespacePrint :: String -> m w
            }

-- | Helper to create a 'EPOptions'
epOptions :: (String -> m a)
          -> (String -> m a)
          -> EPOptions m a
epOptions tokenPrint wsPrint = EPOptions
             { epWhitespacePrint = wsPrint
             , epTokenPrint = tokenPrint
             }

-- | Options which can be used to print as a normal String.
stringOptions :: EPOptions Identity String
stringOptions = epOptions return return

-- | Options which can be used to simply update the AST to be in delta
-- form, without generating output
deltaOptions :: EPOptions Identity ()
deltaOptions = epOptions (\_ -> return ()) (\_ -> return ())

data EPWriter w = EPWriter { output :: !w }

instance Monoid w => Semigroup (EPWriter w) where
  (EPWriter a) <> (EPWriter b) = EPWriter (a <> b)

instance Monoid w => Monoid (EPWriter w) where
  mempty = EPWriter mempty

-- ---------------------------------------------------------------------

-- See Note [ExactPrint Layout bookkeeping]
data LayoutFrame = LayoutFrame
  { lfSaved    :: !LayoutStartCol         -- ^ effective offset at scope entry
  , lfResolved :: !(Maybe LayoutStartCol) -- ^ column of the first token printed in this scope
  }

data ListLayoutFrame = ListLayoutFrame
  { _llfAnchor      :: !(Maybe EpaLocation) -- ^ When printing a list, this is the offset of the list
  , llfAnchorReturn :: !(Maybe EpaLocation) -- ^ Return delta version of the list offset
  }
  -- temporary
  deriving (Data)


data EPState = EPState
             { uAnchorSpan :: !RealSrcSpan -- ^ in pre-changed AST
                                           -- reference frame, from
                                           -- Annotation

             , uListLayout :: [ListLayoutFrame]

             , pAcceptSpan :: Bool -- ^ When we have processed an
                                   -- entry of EpaDelta, accept the
                                   -- next `EpaSpan` start as the
                                   -- current output position. i.e. do
                                   -- not advance epPos. Achieved by
                                   -- setting dPriorEndPosition to the
                                   -- end of the span.

             -- Print phase
             , pPos         :: !Pos -- ^ Current output position
             , pLayout      :: [LayoutFrame]

             -- Delta phase
             , dPriorEndPosition :: !Pos -- ^ End of Position reached
                                         -- when processing the
                                         -- preceding element
             , dLayout     :: [LayoutFrame]

             -- Shared
             , epComments :: ![Comment]
             , epCommentsApplied :: ![[Comment]]
             , epEof :: !(Maybe (RealSrcSpan, RealSrcSpan))
             }

-- ---------------------------------------------------------------------

-- AZ:TODO: this can just be a function :: (EpAnn a) -> Entry
class HasEntry ast where
  fromAnn :: ast -> Entry

class HasTrailing a where
  trailing :: a -> [TrailingAnn]
  setTrailing :: a -> [TrailingAnn] -> a

setAnchorEpa :: (HasTrailing an)
             => EpAnn an -> EpaLocation -> [TrailingAnn] -> EpAnnComments -> EpAnn an
setAnchorEpa (EpAnn _ an _) anc ts cs = EpAnn anc (setTrailing an ts)          cs

setAnchorHsModule :: HsModule GhcPs -> EpaLocation -> EpAnnComments -> HsModule GhcPs
setAnchorHsModule hsmod anc cs = hsmod { hsmodExt = (hsmodExt hsmod) {hsmodAnn = an'} }
  where
    anc' = anc
    an' = setAnchorEpa (hsmodAnn $ hsmodExt hsmod) anc' [] cs

setAnchorAn :: (HasTrailing an)
             => LocatedAn an a -> EpaLocation -> [TrailingAnn] -> EpAnnComments -> LocatedAn an a
setAnchorAn (L (EpAnn _ an _) a) anc ts cs = (L (EpAnn anc (setTrailing an ts) cs) a)
     -- `debug` ("setAnchorAn: anc=" ++ showAst anc)

-- ---------------------------------------------------------------------

-- | Key entry point.  Switches to an independent AST element with its
-- own annotation, calculating new offsets, etc
markAnnotated :: (Monad m, Monoid w, ExactPrint a) => a -> EP w m a
markAnnotated a = enterAnn (getAnnotationEntry a) a -- See Note [Exact print main loop]

{-
Note [Exact print main loop]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Exact printing is the process of taking the ParsedSource, or some
subtree from it, and rendering it to a string, which accurately
reflects the original source that was parsed, except detail of
whitespace (such as spaces vs tabs) is discarded.

The ParsedSource or fragment from it must implement the ExactPrint
class, and this file does that, as well as supporting machinery to
drive the process. The ExactPrint class is described later in this
note.

The entry point for exact printing is the exactPrint function, defined
as

  exactPrint :: ExactPrint ast => ast -> String
  exactPrint ast = snd $ runIdentity (runEP stringOptions (markAnnotated ast))

  type EP w m a = RWST (EPOptions m w) (EPWriter w) EPState m a

  runEP :: (Monad m) => EPOptions m w -> EP w m a -> m (a, w)
  runEP epReader action = do
    (ast, w) <- evalRWST action epReader defaultEPState
    return (ast, output w)

  data EPWriter w = EPWriter { output :: !w }

  data EPOptions m w = EPOptions
              { epTokenPrint :: String -> m w
              , epWhitespacePrint :: String -> m w
              }

This offers some flexibility in how the output is produced, in that
the EpWriter and EPOptions work together, defining an output type and
a function to render whitespace and non-whitepace.

In normal operation (via exactPrint) these are simply returning the
string unchanged and accumulating a larger string. But it has also been
used to render an HTML version of the source as it prints.

The main reason exact print exists is to make it easier for tool
writers to manipulate the ParsedSource, and render this back to the
original source, except for the changed parts. One manipulation is to
simply take say a FunBind with its signature from one place in the
code to another. When doing this, the original parsed locations are no
longer useful when rendering the source back to a string. To enable
this, we have another entry point, for converting all absolute
locations to relative ones, using DeltaPos, which captures the line
and col offset relative to the prior output.

The function to do this is

  makeDeltaAst :: ExactPrint ast => ast -> ast
  makeDeltaAst ast = fst $ runIdentity (runEP deltaOptions (markAnnotated ast))

The implementation is practically identical for exactPrint and
makeDeltaAst, they simply return the second or first part of the same
calculation.

This simplifies the implementation of the required ExactPrint
implmentations, in that we only need one per ast item, which encodes
how to print it, and this print process does bookkeeping to keep track
of what spacing it used when doing the print, so it can return the
updated item, with the original absolute SrcSpan's converted to
DeltaPos values instead.

This information is captured in the XRec/Anno instances used in GHC
Hs, which are mostly LocatedA a, defined as

  GenLocated (EpAnn [TrailingAnn]) a

  data EpAnn ann
    = EpAnn { entry   :: !EpaLocation
            , anns     :: !ann
            , comments :: !EpAnnComments
            }

  data EpaLocation = EpaSpan !SrcSpan
                   | EpaDelta !SrcSpan !DeltaPos [LEpaComment]

When parsed, the entry EpaLocation captures an EpaSpan with the parsed
absolute location. After makeDeltaAst, this instead uses EpaDelta,
including the original SrcSpan, the relative spaceing as a DeltaPos,
and any comments that may come before the item, e.g. comments before a
semicolon.

Both exactPrint and makeDeltaAst call markAnnotated on the item to be
printed, inside the monad machinery.

  markAnnotated :: (Monad m, Monoid w, ExactPrint a) => a -> EP w m a
  markAnnotated a = enterAnn (getAnnotationEntry a) a

This makes use of the ExactPrint instance for the ParsedSource and
for every other part of the ParsedSource as a tree.

  class (Typeable a) => ExactPrint a where
    getAnnotationEntry :: a -> Entry
    exact :: (Monad m, Monoid w) => a -> EP w m a
    setAnnotationAnchor :: a -> EpaLocation -> [TrailingAnn] -> EpAnnComments -> a

- getAnnotationEntry : returns the Entry information, normally derived
                       directly from the EpAnn in the LocatedA enclosing the item.
    Entry contains
    - The location of the first non-comment part of the item to be printed.
    - Any [TrailingAnn] (semis, commas, etc) to follow the item.
    - Any comments associated with the item, but not with enclosed items.
      These comments may also precede or follow the entry location
    - Some technical flags, relating to flushing remaining comments at the
      last (topmost) item, and if the anchor can be updated (see below).

- exact : Do the actual printing of the item, having been put in the right
  place in terms of print location by the main loop, based on a call to
  getAnnotationEntry for it. This printing normally comprises making nested
  markAnnotated calls on the nested items in the current one, e.g.

    exact (HsApp an e1 e2) = do
      e1' <- markAnnotated e1
      e2' <- markAnnotated e2
      return (HsApp an e1' e2')

- setAnnotationAnchor : the main loop printing does two things:
  - produce output, reflecting the items being printed
  - convert all the locations in the item (each an EpaLocation) from its
    EpaSpan version to an EpaDelta one, which is independent of absolute
    location, being the spacing from the previous print output to this
    entry point
  To allow these updated locations to be captured, the item implements
  the setAnnotationAnchor method, which updates the fields of the Entry
  returned by getAnnotationEntry

You will recall

  markAnnotated a = enterAnn (getAnnotationEntry a) a
  enterAnn :: (Monad m, Monoid w, ExactPrint a) => Entry -> a -> EP w m a

enterAnn is the part that is repeatedly called via markAnnotated, to
manage the bookkeeping around printing and calculating the updated
delta positions.

It manages the printing state, adding the new comments from the Entry,
positioning the print head to the entry point, takes account of whether
it is an absolute span or a delta, and prints any comments that must come
before this location.

At this print location, it calls the `exact` method on the item. This
is the only place `exact` can be called. Within `exact` implementations
the `markAnnotated` function should be used instead, to ensure the state
is managed properly for printing.

Once the item is printed via its `exact` method, which normally
recurses via `markAnnotated` into any nested items inside it, the
`enterAnn` function prints any [TrailingAnn] from the entry and any
trailing comments. It then wraps up by calling
`setAnnotationAnchor`with the updated (now delta-based) values for the
Entry

Printing Complicated Items
~~~~~~~~~~~~~~~~~~~~~~~~~~
Sometimes we need to print a sub-item which does not map cleanly onto the
ExactPrint class, usually because there are parts spread through the item
that need to be managed together while printing.

An example is in
https://gitlab.haskell.org/ghc/ghc/-/merge_requests/16321, where
ConDeclGADT needs to print its inner_bindings, but the these in turn
may have parens, e.g.

  data V a where
    MkV4 :: forall a. ((forall b. (Show a => a -> (b -> V a))))

Here there are inner bindings for the first forall, the multiple
parens around the second forall, and the second forall, wrapping the
inner content within this.

But the inner content `Show a => a -> (b -> V a)` had to be printed "inside"
the inner_bindings, to correctly close the nested parens.

The approach in !16321 modified `enterAnn`, to pass in alternate versions
of the `exact` implementation. This works, but it makes an already
complicated function even more complicated.

An ExactPrint-idiomatic approach is to create a helper data structure
to represent this nested organisation, and provide ExactPrint
instances for that.

This is done in
https://gitlab.haskell.org/ghc/ghc/-/merge_requests/16644, using

  data InnerBindings
    = InnerMore (LHsGadtTelescope GhcPs) InnerBindings
    | InnerDone ([LHsContext GhcPs], HsConDeclGADTDetails GhcPs, LHsType GhcPs)

The key part of the ExactPrint instance for this is

  exact  (InnerMore (L l (HsGadtPar (lp, rp))) xs) = do
    lp' <- markEpToken lp
    xs' <- markAnnotated xs
    rp' <- markEpToken rp
    return (InnerMore (L l (HsGadtPar (lp',rp'))) xs')

This first prints the opening paren, prints the balance of the cons list, then
prints the closing paren.

Conversions to and from this structure populate the initial values from
the ConDeclGADT, and retrieve the updated delta-based values after
printing.

Another use of this technique involves HsModuleImpDecls.

-}

-- | For HsModule, because we do not have a proper SrcSpan, we must
-- indicate to flush trailing comments when done.
data FlushComments = FlushComments
                   | NoFlushComments
                   deriving (Eq, Show)

-- | For GenLocated SrcSpan, we construct an entry location but cannot update it.
data CanUpdateAnchor = CanUpdateAnchor
                     | CanUpdateAnchorOnly
                     | NoCanUpdateAnchor
                   deriving (Eq, Show, Data)

data Entry = Entry EpaLocation [TrailingAnn] EpAnnComments FlushComments CanUpdateAnchor
           | NoEntryVal

-- | For flagging whether to capture comments in an EpaDelta or not
data CaptureComments = CaptureComments
                     | NoCaptureComments

mkEntry :: EpaLocation -> [TrailingAnn] -> EpAnnComments -> Entry
mkEntry anc ts cs = Entry anc ts cs NoFlushComments CanUpdateAnchor

instance (HasTrailing a) => HasEntry (EpAnn a) where
  fromAnn (EpAnn anc a cs) = mkEntry anc (trailing a) cs

-- ---------------------------------------------------------------------

instance HasTrailing NoEpAnns where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing EpaLocation where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing EpAnnSumPat where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnList where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing [TrailingAnn] where
  trailing a = a
  setTrailing _ ts = ts

instance HasTrailing AnnParen where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnsIf where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing EpAnnHsCase where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnFieldLabel where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnProjection where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnExplicitSum where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing GrhsAnn where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnSig where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing HsRuleBndrsAnn where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing EpAnnImportDecl where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing AnnsModule where
  -- Report none, as all are used internally
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing NameAnn where
  trailing a = nann_trailing a
  setTrailing a ts = a { nann_trailing = ts }

instance HasTrailing Bool where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing (TokForall, TokRarrow) where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing (TokForall, EpToken ".") where
  trailing _ = []
  setTrailing a _ = a

instance HasTrailing (EpToken "{", EpToken "}") where
  trailing _ = []
  setTrailing a _ = a

-- ---------------------------------------------------------------------

fromAnn' :: (HasEntry a) => a -> Entry
fromAnn' an = case fromAnn an of
  NoEntryVal -> NoEntryVal
  Entry a ts c _ u -> Entry a ts c FlushComments u

-- ---------------------------------------------------------------------

astId :: (Typeable a) => a -> String
astId a = show (typeOf a)

cua :: (Monad m, Monoid w) => CanUpdateAnchor -> EP w m [a] -> EP w m [a]
cua CanUpdateAnchor f = f
cua CanUpdateAnchorOnly _ = return []
cua NoCanUpdateAnchor _ = return []

-- | "Enter" an annotation, by using the associated 'anchor' field as
-- the new reference point for calculating all DeltaPos positions.
-- This is the heart of the exact printing process.
--
-- This is combination of the ghc=exactprint Delta.withAST and
-- Print.exactPC functions and effectively does the delta processing
-- immediately followed by the print processing.  JIT ghc-exactprint.
-- See Note [Exact print main loop]
enterAnn :: (Monad m, Monoid w, ExactPrint a) => Entry -> a -> EP w m a
enterAnn NoEntryVal a = do
  p <- getPosP
  debugM $ "enterAnn:starting:NO ANN:(p,a) =" ++ show (p, astId a)
  r <- exact a
  debugM $ "enterAnn:done:NO ANN:p =" ++ show (p, astId a)
  return r
enterAnn !(Entry anchor' trailing_anns cs flush canUpdateAnchor) a = do
  acceptSpan <- getAcceptSpan
  setAcceptSpan False
  case anchor' of
    EpaDelta _ _ _ -> setAcceptSpan True
    _              -> return ()
  p <- getPosP
  pe0 <- getPriorEndD
  debugM $ "enterAnn:starting:(anchor',p,pe,a) =" ++ show (showAst anchor', p, pe0, astId a)
  prevAnchor <- getAnchorU
  let curAnchor = case anchor' of
        EpaSpan (RealSrcSpan r _) -> r
        _ -> prevAnchor
  debugM $ "enterAnn:(curAnchor):=" ++ show (rs2range curAnchor)
  case canUpdateAnchor of
    CanUpdateAnchor -> pushAppliedComments
    _ -> return ()
  case anchor' of
    EpaDelta _ _ dcs -> do
      debugM $ "enterAnn:Delta:Flushing comments"
      flushComments []
      debugM $ "enterAnn:Delta:Printing prior comments:" ++ showGhc (priorComments cs)
      mapM_ printOneComment (concatMap tokComment $ priorComments cs)
      debugM $ "enterAnn:Delta:Printing EpaDelta comments:" ++ showGhc dcs
      mapM_ printOneComment (concatMap tokComment dcs)
    _ -> do
      debugM $ "enterAnn:Adding comments:" ++ showGhc (priorComments cs)
      addCommentsA (priorComments cs)
  debugM $ "enterAnn:Added comments"
  printCommentsBefore curAnchor
  priorCs <- cua canUpdateAnchor takeAppliedComments -- no pop
  -- -------------------------
  case anchor' of
    EpaDelta _ dp _ -> do
      debugM $ "enterAnn: EpaDelta:" ++ show dp
      -- Set the original anchor as prior end, so the rest of this AST
      -- fragment has a reference
      setPriorEndNoLayoutD (ss2pos curAnchor)
    _ -> do
      if acceptSpan
        then setPriorEndNoLayoutD (ss2pos curAnchor)
        else return ()

  -- -------------------------
  if ((fst $ fst $ rs2range curAnchor) >= 0)
    then
      setAnchorU curAnchor
    else
      debugM $ "enterAnn: not calling setAnchorU for : " ++ show (rs2range curAnchor)
  -- -------------------------------------------------------------------
  -- Make sure the running dPriorEndPosition gets updated according to
  -- the change in the current anchor.

  -- Compute the distance from dPriorEndPosition to the start of the new span.

  -- While processing in the context of the prior anchor, we choose to
  -- enter a new Anchor, which has a defined position relative to the
  -- prior anchor, even if we do not actively output anything at that
  -- point.
  -- Is this edp?

  -- -------------------------------------------------------------------
  -- The first part corresponds to the delta phase, so should only use
  -- delta phase variables -----------------------------------
  -- Calculate offset required to get to the start of the SrcSPan
  !off <- getLayoutOffsetD
  priorEndAfterComments <- getPriorEndD
  let edp' = adjustDeltaForOffset
               -- Use the propagated offset if one is set
               -- Note that we need to use the new offset if it has
               -- changed.
               off (ss2delta priorEndAfterComments curAnchor)
  debugM $ "enterAnn: (edp',off,priorEndAfterComments,curAnchor):" ++ show (edp',off,priorEndAfterComments,rs2range curAnchor)
  let edp'' = case anchor' of
        EpaDelta _ dp _ -> dp
        _ -> edp'
  -- ---------------------------------------------
  med <- getListLayoutAnchor
  let (edp, medr) = case med of
        Nothing -> (edp'', Nothing)
        Just (EpaDelta _ dp _) -> (dp, Nothing)
                   -- Replace original with desired one. Allows all
                   -- list entry values to be DP (1,0)
        Just (EpaSpan ss@(RealSrcSpan r _)) -> (dp, Just (EpaDelta ss dp []))
          where
            dp = adjustDeltaForOffset
                   off (ss2delta priorEndAfterComments r)
        Just (EpaSpan (UnhelpfulSpan r)) -> panic $ "enterAnn: UnhelpfulSpan:" ++ show r
        Just (EpaSpan (GeneratedSrcSpan r)) -> panic $ "enterAnn: UnhelpfulSpan:" ++ show r
  when (isJust med) $ debugM $ "enterAnn:(med,edp)=" ++ showAst (med,edp)
  case medr of
    Just edr -> setListLayoutReturn edr
    Nothing -> return ()

  -- ---------------------------------------------
  -- Preparation complete, perform the action
  let spanStart = ss2pos curAnchor
  when (priorEndAfterComments < spanStart) (do
    debugM $ "enterAnn.dPriorEndPosition:spanStart=" ++ show spanStart
    modify (\s -> s { dPriorEndPosition    = spanStart } ))

  debugM $ "enterAnn: (anchor', curAnchor):" ++ show (anchor', rs2range curAnchor)
  -- debugM $ "enterAnn: (dLHS,spanStart,pec,edp)=" ++ show (off,spanStart,priorEndAfterComments,edp)
  p0 <- getPosP
  d <- getPriorEndD
  debugM $ "enterAnn: (posp, posd)=" ++ show (p0,d)

  -- end of delta phase processing
  -- -------------------------------------------------------------------
  -- start of print phase processing

  advance edp
  debugM $ "enterAnn:exact a starting:" ++ show (showAst anchor')
  a' <- exact a
  debugM $ "enterAnn:exact a done:" ++ show (showAst anchor')

  -- Core recursive exactprint done, start end of Entry processing

  when (flush == FlushComments) $ do
    debugM $ "flushing comments in enterAnn:" ++ showAst (cs, getFollowingComments cs)
    flushComments (getFollowingComments cs)
    debugM $ "flushing comments in enterAnn done"

  !eof <- getEofPos
  case eof of
    Nothing -> return ()
    Just (pos, prior) -> do
       let dp = if pos == prior
             then (DifferentLine 1 0)
             else adjustDeltaForOffset off (origDelta pos prior)
       debugM $ "EOF:(pos,posend,prior,off,dp) =" ++ show (ss2pos pos, ss2posEnd pos, ss2pos prior, off, dp)
       printStringAtLsDelta dp ""
       setEofPos Nothing -- Only do this once

  -- Deal with exit from the current anchor
  when (flush == NoFlushComments) $ do
    printCommentsIn curAnchor -- Make sure all comments in the span are printed

  p1 <- getPosP
  pe1 <- getPriorEndD
  debugM $ "enterAnn:done:(anchor,p,pe,a) =" ++ show (showAst anchor', p1, pe1, astId a')

  case anchor' of
    EpaDelta _ _ _ -> return ()
    EpaSpan (RealSrcSpan rss _) -> do
      setAcceptSpan False
      setPriorEndD (snd $ rs2range rss)
    EpaSpan _ -> return ()

  -- Outside the anchor, mark any trailing
  postCs <- cua canUpdateAnchor takeAppliedCommentsPop
  following <- if (flush == NoFlushComments)
          then do
              let (before, after) = splitAfterTrailingAnns trailing_anns
                                                           (getFollowingComments cs)
              addCommentsA before
              return after
           else return []
  !trailing' <- markTrailing trailing_anns
  addCommentsA following

  -- Update original anchor, comments based on the printing process
  -- TODO:AZ: probably need to put something appropriate in instead of noSrcSpan
  let newAnchor = case anchor' of
          EpaSpan s -> EpaDelta s         edp []
          _         -> EpaDelta noSrcSpan edp []
  let r = case canUpdateAnchor of
            CanUpdateAnchor -> setAnnotationAnchor a' newAnchor trailing' (mkEpaComments priorCs postCs)
            CanUpdateAnchorOnly -> setAnnotationAnchor a' newAnchor [] emptyComments
            NoCanUpdateAnchor -> a'
  return r

-- ---------------------------------------------------------------------

-- | Split the span following comments into ones that occur prior to
-- the last trailing ann, and ones after.
splitAfterTrailingAnns :: [TrailingAnn] -> [LEpaComment] -> ([LEpaComment], [LEpaComment])
splitAfterTrailingAnns [] cs = ([], cs)
splitAfterTrailingAnns tas cs = (before, after)
  where
    trailing_loc ta = case ta_location ta of
        EpaSpan (RealSrcSpan s _) -> [s]
        _ -> []
    (before, after) = case reverse (concatMap trailing_loc tas) of
        [] -> ([],cs)
        (s:_) -> (b,a)
          where
            s_pos = ss2pos s
            (b,a) = break (\(L ll _) -> (ss2pos $ epaLocationRealSrcSpan ll) > s_pos)
                          cs

-- ---------------------------------------------------------------------

addCommentsA :: (Monad m, Monoid w) => [LEpaComment] -> EP w m ()
addCommentsA csNew = addComments False (concatMap tokComment csNew)

{-
TODO: When we addComments, some may have an anchor that is no longer
valid, as it has been moved and has an anchor_op.

Does an Anchor even make sense for a comment, perhaps it should be an
EpaLocation?

How do we sort them? do we assign a location based on when we add them
to the list, based on the current output pos?  Except the offset is a
delta compared to a reference location.  Need to nail the concept of
the reference location.

By definition it is the current anchor, so work against that. And that
also means that the first entry comment that has moved should not have
a line offset.
-}
addComments :: (Monad m, Monoid w) => Bool -> [Comment] -> EP w m ()
addComments sortNeeded csNew = do
  debugM $ "addComments:csNew" ++ show csNew
  cs <- getUnallocatedComments
  debugM $ "addComments:cs" ++ show cs
  -- We can only sort the comments if we are in the first phase,
  -- where all comments have locations. If any have EpaDelta the
  -- sort will fail, so we do not try.
  if sortNeeded && all noDelta (csNew ++ cs)
    then putUnallocatedComments (sort (cs ++ csNew))
    else putUnallocatedComments (cs ++ csNew)

noDelta :: Comment -> Bool
noDelta c = case commentLoc c of
    EpaSpan _ -> True
    _ -> False

-- ---------------------------------------------------------------------

-- | Just before we print out the EOF comments, flush the remaining
-- ones in the state.
flushComments :: (Monad m, Monoid w) => [LEpaComment] -> EP w m ()
flushComments !trailing_anns = do
  debugM $ "flushComments entered: " ++ showAst trailing_anns
  addCommentsA trailing_anns
  debugM $ "flushComments after addCommentsA"
  cs <- getUnallocatedComments
  debugM $ "flushComments: got cs"
  debugM $ "flushing comments starting: cs" ++ showAst cs
  mapM_ printOneComment cs
  putUnallocatedComments []
  debugM $ "flushing comments done"

-- ---------------------------------------------------------------------

epTokensToComments :: (Monad m, Monoid w)
  => String -> [EpToken tok] -> EP w m ()
epTokensToComments kw toks
  = addComments True (concatMap (\(EpTok ss) -> [mkKWComment kw (epaToNoCommentsLocation ss)]) toks)

-- ---------------------------------------------------------------------

-- Temporary function to simply reproduce the "normal" pretty printer output
withPpr :: (Monad m, Monoid w, Outputable a) => a -> EP w m a
withPpr a = do
  ss <- getAnchorU
  debugM $ "withPpr: ss=" ++ show ss
  printStringAtRs' ss (showPprUnsafe a)
  return a

-- ---------------------------------------------------------------------

-- | An AST fragment with an annotation must be able to return the
-- requirements for nesting another one, captured in an 'Entry', and
-- to be able to use the rest of the exactprint machinery to print the
-- element.  In the analogy to Outputable, 'exact' plays the role of
-- 'ppr'.
class (Typeable a) => ExactPrint a where
  getAnnotationEntry :: a -> Entry
  setAnnotationAnchor :: a -> EpaLocation -> [TrailingAnn] -> EpAnnComments -> a
  exact :: (Monad m, Monoid w) => a -> EP w m a

-- ---------------------------------------------------------------------
-- Start of utility functions
-- ---------------------------------------------------------------------

printSourceTextAA :: (Monad m, Monoid w) => SourceText -> String -> EP w m ()
printSourceTextAA (NoSourceText) txt   = printStringAdvanceA  txt >> return ()
printSourceTextAA (SourceText   txt) _ = printStringAdvanceA  (unpackFS txt) >> return ()

-- ---------------------------------------------------------------------

printStringAtRs :: (Monad m, Monoid w) => RealSrcSpan -> String -> EP w m EpaLocation
printStringAtRs pa str = printStringAtRsC CaptureComments pa str

printStringAtRsC :: (Monad m, Monoid w)
  => CaptureComments -> RealSrcSpan -> String -> EP w m EpaLocation
printStringAtRsC capture pa str = do
  debugM $ "printStringAtRsC: pa=" ++ showAst pa
  printCommentsBefore pa
  pe <- getPriorEndD
  debugM $ "printStringAtRsC:pe=" ++ show pe
  let p = ss2delta pe pa
  p' <- adjustDeltaForOffsetM p
  debugM $ "printStringAtRsC:(p,p')=" ++ show (p,p')
  printStringAtLsDelta p' str
  setPriorEndASTD pa
  cs' <- case capture of
    CaptureComments -> takeAppliedComments
    NoCaptureComments -> return []
  debugM $ "printStringAtRsC:cs'=" ++ show cs'
  debugM $ "printStringAtRsC:p'=" ++ showAst p'
  debugM $ "printStringAtRsC: (EpaDelta p' [])=" ++ showAst (EpaDelta noSrcSpan p' NoComments)
  debugM $ "printStringAtRsC: (EpaDelta p' (map comment2LEpaComment cs'))=" ++ showAst (EpaDelta noSrcSpan p' (map comment2LEpaComment cs'))
  return (EpaDelta (RealSrcSpan pa Strict.Nothing) p' (map comment2LEpaComment cs'))

printStringAtRs' :: (Monad m, Monoid w) => RealSrcSpan -> String -> EP w m ()
printStringAtRs' pa str = printStringAtRsC NoCaptureComments pa str >> return ()

-- ---------------------------------------------------------------------

printStringAtMLoc' :: (Monad m, Monoid w)
  => Maybe EpaLocation -> String -> EP w m (Maybe EpaLocation)
printStringAtMLoc' (Just aa) s = Just <$> printStringAtAA aa s
printStringAtMLoc' Nothing s = do
  printStringAtLsDelta (SameLine 1) s
  return (Just (EpaDelta noSrcSpan (SameLine 1) []))

printStringAtMLocL :: (Monad m, Monoid w)
  => a -> Lens a (Maybe EpaLocation) -> String -> EP w m a
printStringAtMLocL an l s = do
  r <- go (view l an) s
  return (set l r an)
  where
    go (Just aa) str = Just <$> printStringAtAA aa str
    go Nothing str = do
      printStringAtLsDelta (SameLine 1) str
      return (Just (EpaDelta noSrcSpan (SameLine 1) []))

printStringAdvanceA :: (Monad m, Monoid w) => String -> EP w m ()
printStringAdvanceA str = printStringAtAA (EpaDelta noSrcSpan (SameLine 0) []) str >> return ()

printStringAtA :: (Monad m, Monoid w) => EpAnn a -> String -> EP w m (EpAnn a)
printStringAtA ann s = do
  l' <- printStringAtAA (entry ann) s
  return ann { entry = l' }

printStringAtAA :: (Monad m, Monoid w) => EpaLocation -> String -> EP w m EpaLocation
printStringAtAA el str = printStringAtAAC CaptureComments el str

printStringAtAAC :: (Monad m, Monoid w)
  => CaptureComments -> EpaLocation -> String -> EP w m EpaLocation
printStringAtAAC capture (EpaSpan (RealSrcSpan r _)) s = printStringAtRsC capture r s
printStringAtAAC _capture l@(EpaSpan (UnhelpfulSpan UnhelpfulNoLocationInfo)) _s = return l
printStringAtAAC _capture (EpaSpan ss) _s = error $ "printStringAtAAC:ss=" ++ show ss
printStringAtAAC capture (EpaDelta ss d cs) s = do
  mapM_ printOneComment $ concatMap tokComment cs
  pe1 <- getPriorEndD
  p1 <- getPosP
  printStringAtLsDelta d s
  p2 <- getPosP
  pe2 <- getPriorEndD
  debugM $ "printStringAtAA:(pe1,pe2,p1,p2)=" ++ show (pe1,pe2,p1,p2)
  setPriorEndASTPD (pe1,pe2)
  cs' <- case capture of
    CaptureComments -> takeAppliedComments
    NoCaptureComments -> return []
  debugM $ "printStringAtAA:(pe1,pe2,p1,p2,cs')=" ++ show (pe1,pe2,p1,p2,cs')
  return (EpaDelta ss d (map comment2LEpaComment cs'))

-- ---------------------------------------------------------------------

markExternalSourceTextA :: (Monad m, Monoid w) => EpAnn a -> SourceText -> String -> EP w m (EpAnn a)
markExternalSourceTextA ann src txt = do
  l' <- mark_source_text ann src txt
  return (ann { entry = l'})
  where
    mark_source_text l NoSourceText txt'   = printStringAtAA (entry l) txt'
    mark_source_text l (SourceText txt') _ = printStringAtAA (entry l) (unpackFS txt')

-- ---------------------------------------------------------------------

markEpToken :: forall m w tok . (Monad m, Monoid w, KnownSymbol tok)
  => EpToken tok -> EP w m (EpToken tok)
markEpToken (EpTok aa) = do
  aa' <- printStringAtAA aa (symbolVal (Proxy @tok))
  return (EpTok aa')

markEpToken1 :: forall m w tok . (Monad m, Monoid w, KnownSymbol tok)
  => [EpToken tok] -> EP w m [EpToken tok]
markEpToken1 [] = return []
markEpToken1 (h:t) = do
  h' <- markEpToken h
  return (h':t)

markEpUniToken :: forall m w tok utok . (Monad m, Monoid w, KnownSymbol tok, KnownSymbol utok)
  => EpUniToken tok utok -> EP w m (EpUniToken tok utok)
markEpUniToken (EpUniTok aa isUnicode)  = do
  aa' <- case isUnicode of
    NormalSyntax  -> printStringAtAA aa (symbolVal (Proxy @tok))
    UnicodeSyntax -> printStringAtAA aa (symbolVal (Proxy @utok))
  return (EpUniTok aa' isUnicode)

-- | Used only when printing semis in a layout context. It needs to
-- | consume the extraDP
markEpTokenExtra :: forall m w tok . (Monad m, Monoid w, KnownSymbol tok)
  => EpToken tok -> EP w m (EpToken tok)
markEpTokenExtra (EpTok aa) = do
  med <- getListLayoutAnchor
  case (med, aa) of
    (Nothing, _) -> EpTok <$> printStringAtAA aa (symbolVal (Proxy @tok))
    -- a token with no location prints nothing: leave extraDP pending
    -- for whatever really comes first
    (Just (EpaSpan s@(RealSrcSpan r _)), _) -> do

      -- TODO:AZ: check how this works, on exact print side.
      --          Set the returned extra dp to take account of comments
      !off <- getLayoutOffsetD
      !priorEndAfterComments <- getPriorEndD
      let dp = adjustDeltaForOffset off (ss2delta priorEndAfterComments r)

      -- Use the span start with and according to symbol length
      -- so the dPriorEndPosition ends up correct
      let symbolStr = symbolVal (Proxy @tok)
      let start = realSrcSpanStart r
          end = mkSrcLoc (srcLocFile start)
                         (srcLocLine start)
                         (srcLocCol start + length symbolStr)
          s' = mkSrcSpan (srcSpanStart s) end
      aa' <- printStringAtAA (EpaSpan s') symbolStr
      setListLayoutReturn aa'
      -- The layout will position things, so the delta for this token becomes zero
      -- TODO:AZ: How can comments intervene? This should always be zero.
      --          And this dp sorts out printing after delta. It should have
      --           zero impact on first pass.
      return (EpTok (EpaDelta s dp []))
    (Just _, EpaDelta{}) -> do
      EpTok <$> printStringAtAA aa (symbolVal (Proxy @tok))  -- own delta already correct
    (Just d@EpaDelta{}, _) -> do
      aa' <- printStringAtAA d (symbolVal (Proxy @tok))
      setListLayoutReturn aa'
      return (EpTok aa')
    (_, _) -> return (EpTok aa)

-- ---------------------------------------------------------------------

markAnnOpen' :: (Monad m, Monoid w)
  => Maybe EpaLocation -> SourceText -> String -> EP w m (Maybe EpaLocation)
markAnnOpen' ms NoSourceText txt   = printStringAtMLoc' ms txt
markAnnOpen' ms (SourceText txt) _ = printStringAtMLoc' ms $ unpackFS txt

markAnnOpen'' :: (Monad m, Monoid w)
  => EpaLocation -> SourceText -> String -> EP w m EpaLocation
markAnnOpen'' el NoSourceText txt   = printStringAtAA el txt
markAnnOpen'' el (SourceText txt) _ = printStringAtAA el $ unpackFS txt

-- ---------------------------------------------------------------------

markOpeningParen, markClosingParen :: (Monad m, Monoid w) => AnnParen -> EP w m AnnParen
markOpeningParen an = markParenO an
markClosingParen an = markParenC an

markParenO :: (Monad m, Monoid w) => AnnParen -> EP w m AnnParen
markParenO (AnnParens o c) = do
  o' <- markEpToken o
  return (AnnParens o' c)
markParenO (AnnParensHash o c) = do
  o' <- markEpToken o
  return (AnnParensHash o' c)

markParenC :: (Monad m, Monoid w) => AnnParen -> EP w m AnnParen
markParenC (AnnParens o c) = do
  c' <- markEpToken c
  return (AnnParens o c')
markParenC (AnnParensHash o c) = do
  c' <- markEpToken c
  return (AnnParensHash o c')

-- ---------------------------------------------------------------------
-- Bare bones Optics
-- Base on From https://hackage.haskell.org/package/lens-tutorial-1.0.3/docs/Control-Lens-Tutorial.html

type Lens    a b = forall f . Functor f => (b -> f        b) -> (a -> f        a)
type Getting a b =                         (b -> Const  b b) -> (a -> Const b  a)
type ASetter a b =                         (b -> Identity b) -> (a -> Identity a)

view :: MonadReader s m => Getting s a -> m a
view l = Reader.asks (getConst . l Const)
{-# INLINE view #-}

over :: ASetter a b -> (b -> b) -> (a -> a)
over l f = runIdentity . l (Identity . f)
{-# INLINE over #-}

set  :: Lens a b -> b -> a -> a
set lens b = over lens (\_ -> b)
{-# INLINE set #-}

{-
Question: How do I combine lenses?

Answer: You compose them, using function composition (Yes, really!)

You can think of the function composition operator as having this type:

(.) :: Lens' a b -> Lens' b c -> Lens' a c
-}

-- ---------------------------------------------------------------------
-- Lenses

-- data EpAnn ann
--   = EpAnn { entry   :: !Anchor
--            , anns     :: !ann
--            , comments :: !EpAnnComments
--            }

lepa :: Lens (EpAnn a) a
lepa k epAnn = fmap (\newAnns -> epAnn { anns = newAnns })
                    (k (anns epAnn))

-- data AnnsModule
--   = AnnsModule {
--     am_sig :: Maybe (EpToken "signature"),
--     am_mod :: Maybe (EpToken "module"),
--     am_where :: Maybe (EpToken "where"),
--     am_decls :: [TrailingAnn],
--     am_cs    :: [LEpaComment],
--     am_eof   :: Maybe (RealSrcSpan, RealSrcSpan)
--     } deriving (Data, Eq)

lam_mod :: Lens AnnsModule (EpToken "module")
lam_mod k annsModule = fmap (\newAnns -> annsModule { am_mod = newAnns })
                            (k (am_mod annsModule))

lam_where :: Lens AnnsModule (EpToken "where")
lam_where k annsModule = fmap (\newAnns -> annsModule { am_where = newAnns })
                              (k (am_where annsModule))

-- lam_decls :: Lens AnnsModule AnnList
-- lam_decls k annsModule = fmap (\newAnns -> annsModule { am_decls = newAnns })
--                               (k (am_decls annsModule))


-- data EpAnnImportDecl = EpAnnImportDecl
--   { importDeclAnnImport    :: EpToken "import" -- ^ The location of the @import@ keyword
--   , importDeclAnnPragma    :: Maybe (EpaLocation, EpToken "#-}") -- ^ The locations of @{-# SOURCE@ and @#-}@ respectively
--   , importDeclAnnSafe      :: Maybe (EpToken "safe") -- ^ The location of the @safe@ keyword
--   , importDeclAnnLevel     :: Maybe EpAnnLevel -- ^ The location of the @splice@ or @quote@ keyword
--   , importDeclAnnQualified :: Maybe (EpToken "qualified") -- ^ The location of the @qualified@ keyword
--   , importDeclAnnPackage   :: Maybe EpaLocation -- ^ The location of the package name (when using @-XPackageImports@)
--   , importDeclAnnAs        :: Maybe (EpToken "as") -- ^ The location of the @as@ keyword
--   } deriving (Data)

limportDeclAnnImport :: Lens EpAnnImportDecl (EpToken "import")
limportDeclAnnImport k annImp = fmap (\new -> annImp { importDeclAnnImport = new })
                                     (k (importDeclAnnImport annImp))

-- limportDeclAnnPragma :: Lens EpAnnImportDecl (Maybe (EpaLocation, EpaLocation))
-- limportDeclAnnPragma k annImp = fmap (\new -> annImp { importDeclAnnPragma = new })
--                                      (k (importDeclAnnPragma annImp))

limportDeclAnnSafe :: Lens EpAnnImportDecl (Maybe (EpToken "safe"))
limportDeclAnnSafe k annImp = fmap (\new -> annImp { importDeclAnnSafe = new })
                                     (k (importDeclAnnSafe annImp))

limportDeclAnnLevel :: Lens EpAnnImportDecl (Maybe EpAnnLevel)
limportDeclAnnLevel k annImp = fmap (\new -> annImp { importDeclAnnLevel = new })
                                     (k (importDeclAnnLevel annImp))

limportDeclAnnQualified :: Lens EpAnnImportDecl (Maybe (EpToken "qualified"))
limportDeclAnnQualified k annImp = fmap (\new -> annImp { importDeclAnnQualified = new })
                                     (k (importDeclAnnQualified annImp))

limportDeclAnnPackage :: Lens EpAnnImportDecl (Maybe EpaLocation)
limportDeclAnnPackage k annImp = fmap (\new -> annImp { importDeclAnnPackage = new })
                                     (k (importDeclAnnPackage annImp))

-- limportDeclAnnAs :: Lens EpAnnImportDecl (Maybe EpaLocation)
-- limportDeclAnnAs k annImp = fmap (\new -> annImp { importDeclAnnAs = new })
--                                      (k (importDeclAnnAs annImp))

-- -------------------------------------

lfst :: Lens (a,b) a
lfst k parent = fmap (\new -> (new, snd parent))
                     (k (fst parent))

lsnd :: Lens (b,a) a
lsnd k parent = fmap (\new -> (fst parent, new))
                     (k (snd parent))

-- -------------------------------------
-- data AnnExplicitSum
--   = AnnExplicitSum {
--       aesParens     :: AnnParen,
--       aesBarsBefore :: [EpToken "|"],
--       aesBarsAfter  :: [EpToken "|"]
--       } deriving Data

laesParens :: Lens AnnExplicitSum AnnParen
laesParens k parent = fmap (\new -> parent { aesParens = new })
                           (k (aesParens parent))

laesBarsBefore :: Lens AnnExplicitSum [EpToken "|"]
laesBarsBefore k parent = fmap (\new -> parent { aesBarsBefore = new })
                               (k (aesBarsBefore parent))

laesBarsAfter :: Lens AnnExplicitSum [EpToken "|"]
laesBarsAfter k parent = fmap (\new -> parent { aesBarsAfter = new })
                               (k (aesBarsAfter parent))

-- -------------------------------------
-- data AnnFieldLabel
--   = AnnFieldLabel {
--       afDot :: Maybe (EpToken ".")
--       } deriving Data

lafDot :: Lens AnnFieldLabel (Maybe (EpToken "."))
lafDot k parent = fmap (\new -> parent { afDot = new })
                         (k (afDot parent))

-- -------------------------------------
-- data AnnProjection
--   = AnnProjection {
--       apOpen  :: EpToken "(",
--       apClose :: EpToken ")"
--       } deriving Data

lapOpen :: Lens AnnProjection (EpToken "(")
lapOpen k parent = fmap (\new -> parent { apOpen = new })
                         (k (apOpen parent))

lapClose :: Lens AnnProjection (EpToken ")")
lapClose k parent = fmap (\new -> parent { apClose = new })
                         (k (apClose parent))

-- -------------------------------------
-- data AnnsIf
--   = AnnsIf {
--       aiIf       :: EpToken "if",
--       aiThen     :: EpToken "then",
--       aiElse     :: EpToken "else",
--       aiThenSemi :: Maybe (EpToken ";"),
--       aiElseSemi :: Maybe (EpToken ";")
--       } deriving Data

laiIf :: Lens AnnsIf (EpToken "if")
laiIf k parent = fmap (\new -> parent { aiIf = new })
                      (k (aiIf parent))

laiThen :: Lens AnnsIf (EpToken "then")
laiThen k parent = fmap (\new -> parent { aiThen = new })
                        (k (aiThen parent))

laiElse :: Lens AnnsIf (EpToken "else")
laiElse k parent = fmap (\new -> parent { aiElse = new })
                        (k (aiElse parent))

laiThenSemi :: Lens AnnsIf (Maybe (EpToken ";"))
laiThenSemi k parent = fmap (\new -> parent { aiThenSemi = new })
                            (k (aiThenSemi parent))

laiElseSemi :: Lens AnnsIf (Maybe (EpToken ";"))
laiElseSemi k parent = fmap (\new -> parent { aiElseSemi = new })
                            (k (aiElseSemi parent))

-- -------------------------------------

-- data AnnParen
--   = AnnParen {
--       ap_adornment :: ParenType,
--       ap_open      :: EpaLocation,
--       ap_close     :: EpaLocation
--       } deriving (Data)

-- lap_open :: Lens AnnParen EpaLocation
-- lap_open k parent = fmap (\new -> parent { ap_open = new })
--                          (k (ap_open parent))

-- lap_close :: Lens AnnParen EpaLocation
-- lap_close k parent = fmap (\new -> parent { ap_close = new })
--                           (k (ap_close parent))

-- -------------------------------------
-- data EpAnnHsCase = EpAnnHsCase
--       { hsCaseAnnCase :: EpToken "case"
--       , hsCaseAnnOf   :: EpToken "of"
--       } deriving Data

lhsCaseAnnCase :: Lens EpAnnHsCase (EpToken "case")
lhsCaseAnnCase k parent = fmap (\new -> parent { hsCaseAnnCase = new })
                               (k (hsCaseAnnCase parent))

lhsCaseAnnOf :: Lens EpAnnHsCase (EpToken "of")
lhsCaseAnnOf k parent = fmap (\new -> parent { hsCaseAnnOf = new })
                               (k (hsCaseAnnOf parent))

-- ---------------------------------------------------------------------

-- data HsRuleBndrsAnn
--   = HsRuleBndrsAnn
--        { rb_tyanns :: Maybe (TokForall, EpToken ".")
--        , rb_tmanns :: Maybe (TokForall, EpToken ".")
--        }

lrb_tyanns :: Lens HsRuleBndrsAnn (Maybe (TokForall, EpToken "."))
lrb_tyanns k parent = fmap (\new -> parent { rb_tyanns = new })
                               (k (rb_tyanns parent))

ff :: Maybe (a,b) -> (Maybe a,Maybe b)
ff Nothing = (Nothing, Nothing)
ff (Just (a,b)) = (Just a, Just b)


gg :: (Maybe a,Maybe b) -> Maybe (a,b)
gg (Nothing, Nothing) = Nothing
gg (Just a, Just b) = Just (a,b)
gg _ = error "gg:expecting two Nothing or two Just"

lff :: Lens (Maybe (a,b)) (Maybe a,Maybe b)
lff k parent = fmap (\new -> gg new)
                    (k (ff parent))

-- (.) :: Lens' a b -> Lens' b c -> Lens' a c
lrb_tyanns_fst :: Lens HsRuleBndrsAnn (Maybe TokForall)
lrb_tyanns_fst = lrb_tyanns . lff . lfst

lrb_tyanns_snd :: Lens HsRuleBndrsAnn (Maybe (EpToken "."))
lrb_tyanns_snd = lrb_tyanns . lff . lsnd

lrb_tmanns :: Lens HsRuleBndrsAnn (Maybe (TokForall, EpToken "."))
lrb_tmanns k parent = fmap (\new -> parent { rb_tmanns = new })
                               (k (rb_tmanns parent))

lrb_tmanns_fst :: Lens HsRuleBndrsAnn (Maybe TokForall)
lrb_tmanns_fst = lrb_tmanns . lff . lfst

lrb_tmanns_snd :: Lens HsRuleBndrsAnn (Maybe (EpToken "."))
lrb_tmanns_snd = lrb_tmanns . lff . lsnd

-- ---------------------------------------------------------------------
-- data GrhsAnn
--   = GrhsAnn {
--       ga_vbar :: Maybe (EpToken "|"),
--       ga_sep  :: Either (EpToken "=") TokRarrow -- ^ Match separator location, `=` or `->`
--       } deriving (Data)

lga_vbar :: Lens GrhsAnn (Maybe (EpToken "|"))
lga_vbar k parent = fmap (\new -> parent { ga_vbar = new })
                                (k (ga_vbar parent))

lga_sep :: Lens GrhsAnn (Either (EpToken "=") TokRarrow)
lga_sep k parent = fmap (\new -> parent { ga_sep = new })
                                (k (ga_sep parent))

-- ---------------------------------------------------------------------
-- data EpAnnSumPat = EpAnnSumPat
--       { sumPatParens      :: AnnParen
--       , sumPatVbarsBefore :: [EpToken "|"]
--       , sumPatVbarsAfter  :: [EpToken "|"]
--       } deriving Data

lsumPatParens :: Lens EpAnnSumPat AnnParen
lsumPatParens k parent = fmap (\new -> parent { sumPatParens = new })
                              (k (sumPatParens parent))

lsumPatVbarsBefore :: Lens EpAnnSumPat [EpToken "|"]
lsumPatVbarsBefore k parent = fmap (\new -> parent { sumPatVbarsBefore = new })
                              (k (sumPatVbarsBefore parent))

lsumPatVbarsAfter :: Lens EpAnnSumPat [EpToken "|"]
lsumPatVbarsAfter k parent = fmap (\new -> parent { sumPatVbarsAfter = new })
                              (k (sumPatVbarsAfter parent))

-- ---------------------------------------------------------------------
-- data EpAnnLam = EpAnnLam
--       { epl_lambda :: EpToken "\\"      -- ^ Location of '\' keyword
--       , epl_case   :: Maybe EpaLocation -- ^ Location of 'case' or
--                                         -- 'cases' keyword, depending
--                                         -- on related 'HsLamVariant'.
--       } deriving Data

lepl_lambda :: Lens EpAnnLam (EpToken "\\")
lepl_lambda k parent = fmap (\new -> parent { epl_lambda = new })
                            (k (epl_lambda parent))

lepl_case :: Lens EpAnnLam (Maybe EpaLocation)
lepl_case k parent = fmap (\new -> parent { epl_case = new })
                          (k (epl_case parent))


-- End of lenses
-- ---------------------------------------------------------------------

-- markLensKw' :: (Monad m, Monoid w)
--   => EpAnn a -> Lens a EpaLocation -> AnnKeywordId -> EP w m (EpAnn a)
-- markLensKw' (EpAnn anc a cs) l kw = do
--   loc <- markKwA kw (view l a)
--   return (EpAnn anc (set l loc a) cs)

-- markLensKw :: (Monad m, Monoid w)
--   => a -> Lens a EpaLocation -> AnnKeywordId -> EP w m a
-- markLensKw a l kw = do
--   loc <- markKwA kw (view l a)
--   return (set l loc a)


-- markLensKwM :: (Monad m, Monoid w)
--   => EpAnn a -> Lens a (Maybe EpaLocation) -> AnnKeywordId -> EP w m (EpAnn a)
-- markLensKwM (EpAnn anc a cs) l kw = do
--   new <- go (view l a)
--   return (EpAnn anc (set l new a) cs)
--   where
--     go Nothing = return Nothing
--     go (Just s) = Just <$> markKwA kw s

-- markLensKwM' :: (Monad m, Monoid w)
--   => a -> Lens a (Maybe EpaLocation) -> AnnKeywordId -> EP w m a
-- markLensKwM' a l kw = do
--   loc <- mapM (markKwA kw) (view l a)
--   return (set l loc a)

markLensTok :: (Monad m, Monoid w, KnownSymbol sym)
  => EpAnn a -> Lens a (EpToken sym) -> EP w m (EpAnn a)
markLensTok (EpAnn anc a cs) l = do
  new <- markEpToken (view l a)
  return (EpAnn anc (set l new a) cs)

-- ---------------------------------------------------------------------

markLensFun' :: (Monad m, Monoid w)
  => EpAnn ann -> Lens ann t -> (t -> EP w m t) -> EP w m (EpAnn ann)
markLensFun' epann l f = markLensFun epann (lepa . l) f

markLensFun :: (Monad m, Monoid w)
  => ann -> Lens ann t -> (t -> EP w m t) -> EP w m ann
markLensFun a l f = do
  t' <- f (view l a)
  return (set l t' a)

-- -------------------------------------

markEpaLocationAll :: (Monad m, Monoid w)
  => [EpaLocation] -> String -> EP w m [EpaLocation]
markEpaLocationAll locs str = mapM (\l -> printStringAtAA l str) locs

-- | Print a keyword encoded in a 'TrailingAnn'
markKwT :: (Monad m, Monoid w) => TrailingAnn -> EP w m TrailingAnn
markKwT (AddSemiAnn tok)    = AddSemiAnn    <$> markEpToken tok
markKwT (AddCommaAnn tok)   = AddCommaAnn   <$> markEpToken tok
markKwT (AddVbarAnn tok)    = AddVbarAnn    <$> markEpToken tok
markKwT (AddDarrowAnn tok)  = AddDarrowAnn  <$> markEpUniToken tok

-- ---------------------------------------------------------------------

markAnnListD :: (Monad m, Monoid w)
  => Either (EpToken "[", EpToken "]") AnnList
  -> EP w m a
  -> EP w m (Either (EpToken "[", EpToken "]") AnnList, a)
markAnnListD (Left (o,c)) action = do
  o' <- markEpToken o
  r <- action
  c' <- markEpToken c
  return (Left (o',c'), r)
markAnnListD (Right ann) action = do
  (ann',r) <- markAnnListA ann action
  return (Right ann',r)

markAnnListA :: (Monad m, Monoid w)
  => AnnList
  -> EP w m a
  -> EP w m (AnnList, a)
markAnnListA (AnnList la semis) action = do
  (r, semis0, la0) <- case la of
         EpVirtualBraces anc -> do
           -- The next non-comment thing that prints will use 'anc' as
           -- its anchor, in addition to whatever it has. So the list
           -- as a whole is anchored at this point
           pushListLayout anc
           -- The semis are included in layout too
           (r0, semis') <- setLayoutBoth $ do
             semis0 <- mapM markEpTokenExtra semis
             r0' <- action
             return (r0', semis0)
           -- Retrieve the updated anchor, for 'makeDelta' processing
           medr <- popListLayout
           -- Always reset, in case the list was empty ('action' printed nothing)
           -- AZ:not needed, we have a stack for this, action returns immediately, pop
           -- clearExtraDPReturn
           return (r0, semis', EpVirtualBraces (fromMaybe anc medr))
         EpNoLayout -> do
           semis' <- mapM markEpToken semis
           r0 <- action
           return (r0, semis', EpNoLayout)
         EpExplicitBraces o c -> do
           o' <- markEpToken o
           semis' <- mapM markEpToken semis
           -- TBD: we use layout for brace-introduced processing too.
           -- This allows consistent spacing wrt the opening brace
           r0 <- setLayoutBoth $ action
           c' <- markEpToken c
           return (r0, semis', EpExplicitBraces o' c')
  return ((AnnList la0 semis0), r)

-- ---------------------------------------------------------------------

printCommentsBefore :: (Monad m, Monoid w) => RealSrcSpan -> EP w m ()
printCommentsBefore ss = do
  cs <- commentAllocationBefore ss
  debugM $ "printCommentsBefore: (ss): " ++ showPprUnsafe (rs2range ss)
  -- debugM $ "printComments: (ss,comment locations): " ++ showPprUnsafe (rs2range ss,map commentLoc cs)
  mapM_ printOneComment cs

printCommentsIn :: (Monad m, Monoid w) => RealSrcSpan -> EP w m ()
printCommentsIn ss = do
  cs <- commentAllocationIn ss
  debugM $ "printCommentsIn: (ss): " ++ showPprUnsafe (rs2range ss)
  -- debugM $ "printComments: (ss,comment locations): " ++ showPprUnsafe (rs2range ss,map commentLoc cs)
  mapM_ printOneComment cs
  debugM $ "printCommentsIn:done"

-- ---------------------------------------------------------------------

printOneComment :: (Monad m, Monoid w) => Comment -> EP w m ()
printOneComment c@(Comment _str loc _r _mo) = do
  debugM $ "printOneComment:c=" ++ showGhc c
  dp <-case loc of
    EpaDelta _ dp _ -> return dp
    EpaSpan (RealSrcSpan r _) -> do
        pe <- getPriorEndD
        debugM $ "printOneComment:pe=" ++ showGhc pe
        let dp = ss2delta pe r
        debugM $ "printOneComment:(dp,pe,loc)=" ++ showGhc (dp,pe,loc)
        adjustDeltaForOffsetM dp
    EpaSpan _ -> return (SameLine 0)
  -- TODO:AZ: does this still make sense?
  --          I think so, leading comments for a list item, transferred as a unit
  mep <- peekListLayoutAnchor
  dp' <- case mep of
    Just (EpaDelta _ edp _) -> do
      debugM $ "printOneComment:edp=" ++ show edp
      return edp
    _ -> return dp
  -- Start of debug printing
  LayoutStartCol dOff <- getLayoutOffsetD
  debugM $ "printOneComment:(dp,dp',dOff,loc)=" ++ showGhc (dp,dp',dOff,loc)
  -- End of debug printing
  updateAndApplyComment c dp'
  printQueuedComment c dp'

updateAndApplyComment :: (Monad m, Monoid w) => Comment -> DeltaPos -> EP w m ()
updateAndApplyComment (Comment str anc pp mo) dp = do
  applyComment (Comment str anc' pp mo)
  where
    ss = case anc of
        EpaSpan ss'       -> ss'
        EpaDelta ss' _ _  -> ss'
    anc' = EpaDelta ss dp NoComments

-- ---------------------------------------------------------------------

commentAllocationBefore :: (Monad m, Monoid w) => RealSrcSpan -> EP w m [Comment]
commentAllocationBefore ss = do
  cs <- getUnallocatedComments
  -- Note: The CPP comment injection may change the file name in the
  -- RealSrcSpan, which affects comparison, as the Ord instance for
  -- RealSrcSpan compares the file first. So we sort via ss2pos
  -- TODO: this is inefficient, use Pos all the way through
  let (earlier,later) = partition (\(Comment _str loc _r _mo) ->
                                     case loc of
                                       EpaSpan (RealSrcSpan r _) -> (ss2pos r) <= (ss2pos ss)
                                       _ -> True -- Choose one
                                  ) cs
  putUnallocatedComments later
  -- debugM $ "commentAllocation:(ss,earlier,later)" ++ show (rs2range ss,earlier,later)
  return earlier

commentAllocationIn :: (Monad m, Monoid w) => RealSrcSpan -> EP w m [Comment]
commentAllocationIn ss = do
  cs <- getUnallocatedComments
  -- Note: The CPP comment injection may change the file name in the
  -- RealSrcSpan, which affects comparison, as the Ord instance for
  -- RealSrcSpan compares the file first. So we sort via ss2pos
  -- TODO: this is inefficient, use Pos all the way through
  let (earlier,later) = partition (\(Comment _str loc _r _mo) ->
                                     case loc of
                                       EpaSpan (RealSrcSpan r _) -> (ss2posEnd r) <= (ss2posEnd ss)
                                       _ -> True -- Choose one
                                  ) cs
  putUnallocatedComments later
  -- debugM $ "commentAllocation:(ss,earlier,later)" ++ show (rs2range ss,earlier,later)
  return earlier

-- ---------------------------------------------------------------------
-- End of utility functions
-- ---------------------------------------------------------------------
-- Start of ExactPrint instances
-- ---------------------------------------------------------------------

-- | Bare Located elements are simply stripped off without further
-- processing.
instance (ExactPrint a) => ExactPrint (Located a) where
  getAnnotationEntry (L l _) = case l of
    UnhelpfulSpan _ -> NoEntryVal
    _ -> Entry (EpaSpan l) [] emptyComments NoFlushComments CanUpdateAnchorOnly

  setAnnotationAnchor (L l a) _anc _ts _cs = L l a

  exact (L l a) = L l <$> markAnnotated a

instance (ExactPrint a) => ExactPrint (LocatedA a) where
  getAnnotationEntry = entryFromLocatedA
  setAnnotationAnchor la anc ts cs = setAnchorAn la anc ts cs
  exact (L la a) = do
    debugM $ "LocatedA a:la loc=" ++ show (ss2range $ locA la)
    a' <- markAnnotated a
    return (L la a')

instance (ExactPrint a) => ExactPrint (LocatedAn NoEpAnns a) where
  getAnnotationEntry = entryFromLocatedA
  setAnnotationAnchor la anc ts cs = setAnchorAn la anc ts cs
  exact (L la a) = do
    a' <- markAnnotated a
    return (L la a')

-- ---------------------------------------------------------------------

instance (ExactPrint a) => ExactPrint (Maybe a) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor ma _ _ _ = ma
  exact ma = mapM markAnnotated ma

instance (ExactPrint a) => ExactPrint (NonEmpty a) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor ls _ _ _ = ls
  exact ls = mapM markAnnotated ls

-- ---------------------------------------------------------------------

-- | 'Located (HsModule GhcPs)' corresponds to 'ParsedSource'
instance ExactPrint (HsModule GhcPs) where
  getAnnotationEntry hsmod = fromAnn' (hsmodAnn $ hsmodExt hsmod)
  -- A bit pointless actually changing anything here
  setAnnotationAnchor hsmod anc _ts cs = setAnchorHsModule hsmod anc cs
                   `debug` ("setAnnotationAnchor hsmod called" ++ showAst (anc,cs))

  exact (HsModule (XModulePs an lo mdeprec mbDoc) mmn mexports imports decls) = do

    let mbDoc' = mbDoc

    (an3, mmn' , mdeprec', mexports') <-
      case mmn of
        Nothing -> return (an, mmn, mdeprec, mexports)
        Just m -> do
          an0 <- markLensTok an lam_mod
          m' <- markAnnotated m

          mdeprec' <- markAnnotated mdeprec

          (mexports', an1) <- case mexports of
             Nothing -> return (Nothing, an0)
             Just exps -> do
               let (op,cp,tcs) = am_exports $ anns an0
               op' <- markEpToken op
               exps' <- mapM markAnnotated (filter notIEDoc exps)
               tcs' <- mapM markEpToken tcs
               cp' <- markEpToken cp
               return (Just exps', an0 { anns = (anns an0) { am_exports = (op',cp',tcs')}})

          an2 <- markLensTok an1 lam_where

          return (an2, Just m', mdeprec', mexports')

    lo0 <- case lo of
        EpExplicitBraces open close -> do
          open' <- markEpToken open
          return (EpExplicitBraces open' close)
        _ -> return lo

    am_decls' <- markTrailing (am_decls $ anns an3)

    mid <- markAnnotated (HsModuleImpDecls (am_cs $ anns an3) imports decls)
    let imports' = id_imps mid
    let decls' = id_decls mid

    lo1 <- case lo0 of
        EpExplicitBraces open close -> do
          close' <- markEpToken close
          return (EpExplicitBraces open close')
        _ -> return lo

    -- Print EOF
    case am_eof $ anns an of
      Nothing -> return ()
      Just (pos, prior) -> do
        debugM $ "am_eof:" ++ showGhc (pos, prior)
        setEofPos (Just (pos, prior))

    let anf = an3 { anns = (anns an3) { am_decls = am_decls', am_cs = [] }}
    debugM $ "HsModule, anf=" ++ showAst anf

    return (HsModule (XModulePs anf lo1 mdeprec' mbDoc') mmn' mexports' imports' decls')

-- ---------------------------------------------------------------------

-- | This is used to ensure the comments are updated into the right
-- place for makeDeltaAst.
data HsModuleImpDecls
    = HsModuleImpDecls {
        id_cs     :: [LEpaComment],
        id_imps   :: [LImportDecl GhcPs],
        id_decls  :: [LHsDecl GhcPs]
    } deriving Data

instance ExactPrint HsModuleImpDecls where
  -- Use an UnhelpfulSpan for the anchor, we are only interested in the comments
  getAnnotationEntry mid = mkEntry (EpaSpan noSrcSpan) [] (EpaComments (id_cs mid))
  setAnnotationAnchor mid _anc _ cs = mid { id_cs = priorComments cs ++ getFollowingComments cs }
     `debug` ("HsModuleImpDecls.setAnnotationAnchor:cs=" ++ showAst cs)
  exact (HsModuleImpDecls cs imports decls) = do
    imports' <- mapM markAnnotated imports
    decls' <- mapM markAnnotated (filter notDocDecl decls)
    return (HsModuleImpDecls cs imports' decls')


-- ---------------------------------------------------------------------

instance ExactPrint HsModuleName where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor n _anc _ cs = n
     `debug` ("HsModuleName.setAnnotationAnchor:cs=" ++ showAst cs)
  exact n = do
    debugM $ "HsModuleName: " ++ showPprUnsafe n
    withPpr n

instance ExactPrint ModuleName where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor n _anc _ cs = n
     `debug` ("ModuleName.setAnnotationAnchor:cs=" ++ showAst cs)
  exact n = do
    debugM $ "ModuleName: " ++ showPprUnsafe n
    withPpr n

-- ---------------------------------------------------------------------

instance ExactPrint (WarningTxt GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (WarningTxt (src, AnnWarningTxt o c (os,cs)) mb_cat ws) = do
    o' <- markAnnOpen'' o src "{-# WARNING"
    mb_cat' <- markAnnotated mb_cat
    os' <- markEpToken os
    ws' <- mapM markAnnotated ws
    cs' <- markEpToken cs
    c' <- markEpToken c
    return (WarningTxt (src, AnnWarningTxt o' c' (os',cs')) mb_cat' ws')

  exact (DeprecatedTxt (src, AnnWarningTxt o c (os,cs)) ws) = do
    o' <- markAnnOpen'' o src "{-# DEPRECATED"
    os' <- markEpToken os
    ws' <- mapM markAnnotated ws
    cs' <- markEpToken cs
    c' <- markEpToken c
    return (DeprecatedTxt (src, AnnWarningTxt o' c' (os',cs')) ws')

instance ExactPrint (InWarningCategory GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (InWarningCategory (tkIn, source) (L l wc)) = do
      tkIn' <- markEpToken tkIn
      L l' (_,wc') <- markAnnotated (L l (source, wc))
      return (InWarningCategory (tkIn', source) (L l' wc'))

instance ExactPrint (SourceText, WarningCategory) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (st, WarningCategory wc) = do
      case st of
          NoSourceText -> printStringAdvance $ "\"" ++ unpackHText wc ++ "\""
          SourceText src -> printStringAdvance $ (unpackFS src)
      return (st, WarningCategory wc)

-- ---------------------------------------------------------------------

instance ExactPrint (ImportDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (ImportDecl (XImportDeclPass ann msrc impl)
                     modname mpkg src st safeflag qualFlag mAs hiding) = do

    ann0a <- markLensFun ann limportDeclAnnImport markEpToken
    let ann0id = ann0a

    -- "{-# SOURCE" and "#-}"
    importDeclAnnPragma' <-
      case msrc of
        SourceText _txt -> do
          debugM $ "ImportDecl sourcetext"
          case importDeclAnnPragma ann0id of
            Just (mo, mc) -> do
              mo' <- markAnnOpen'' mo msrc "{-# SOURCE"
              mc' <- markEpToken mc
              return $ Just (mo', mc')
            Nothing ->  do
              _ <- markAnnOpen' Nothing msrc "{-# SOURCE"
              printStringAtLsDelta (SameLine 1) "#-}"
              return Nothing
        NoSourceText -> return (importDeclAnnPragma ann0id)
    -- pre level
    ann0' <- case st of
        LevelStylePre _ -> markLensFun ann0a limportDeclAnnLevel (\mt -> mapM markEpAnnLevel mt)
        _ -> return ann0a


    ann1 <- if safeflag
      then markLensFun ann0' limportDeclAnnSafe (\mt -> mapM markEpToken mt)
      else return ann0'
    ann2 <-
      case qualFlag of
        QualifiedPre  -- 'qualified' appears in prepositive position.
          -> markLensFun ann1 limportDeclAnnQualified (\ml -> mapM markEpToken ml)
        _ -> return ann1
    ann3 <-
      case mpkg of
       RawPkgQual srcTxt fstStr ->
         printStringAtMLocL ann2 limportDeclAnnPackage $
           sourceTextToString srcTxt (show fstStr)
       _ -> return ann2
    modname' <- markAnnotated modname

    -- post level
    ann3' <- case st of
        LevelStylePost _ -> markLensFun ann3 limportDeclAnnLevel (\mt -> mapM markEpAnnLevel mt)
        _ -> return ann3

    ann4 <-
      case qualFlag of
        QualifiedPost  -- 'qualified' appears in postpositive position.
          -> markLensFun ann3' limportDeclAnnQualified (\ml -> mapM markEpToken ml)
        _ -> return ann3'

    (importDeclAnnAs', mAs') <-
      case mAs of
        Nothing -> return (importDeclAnnAs ann0id, Nothing)
        Just m0 -> do
          a <- mapM markEpToken (importDeclAnnAs ann0id)
          m'' <- markAnnotated m0
          return (a, Just m'')

    (hiding', ann5) <-
      case hiding of
        Nothing -> return (Nothing, ann4)
        Just (isHiding, ies) -> do
          let (tokHiding, tokOP, tokCP, tcs) = importDeclImportList ann4
          tokHiding' <- markEpToken tokHiding
          tokOP' <- markEpToken tokOP
          ies' <- mapM markAnnotated (filter notIEDoc ies)
          tcs' <- mapM markEpToken tcs
          tokCP' <- markEpToken tokCP

          let ann5' = ann4 { importDeclImportList = (tokHiding', tokOP', tokCP', tcs') }
          return (Just (isHiding, ies'), ann5')

    let an'= ann5
    let an2 = an' { importDeclAnnAs = importDeclAnnAs'
                  , importDeclAnnPragma = importDeclAnnPragma'
                  }

    return (ImportDecl (XImportDeclPass an2 msrc impl)
                     modname' mpkg src st safeflag qualFlag mAs' hiding')

markEpAnnLevel :: (Monad m, Monoid w) => EpAnnLevel -> EP w m EpAnnLevel
markEpAnnLevel (EpAnnLevelSplice tok) = EpAnnLevelSplice <$> markEpToken tok
markEpAnnLevel (EpAnnLevelQuote tok) = EpAnnLevelQuote <$> markEpToken tok

-- ---------------------------------------------------------------------

instance ExactPrint (HsDocString GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (MultiLineDocString v decorator (x :| xs)) = do
    printStringAdvance ("-- " ++ printDecorator decorator)
    pe <- getPriorEndD
    debugM $ "MultiLineDocString: (pe,x)=" ++ showAst (pe,x)
    x' <- markAnnotated x
    xs' <- markAnnotated (map dedentDocChunk xs)
    return (MultiLineDocString v decorator (x' :| xs'))
  exact x = do
    -- TODO: can this happen?
    debugM $ "Not exact printing:" ++ showAst x
    return x

instance ExactPrint HsDocStringChunk where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact chunk = do
    printStringAdvance ("--" ++ unpackHDSC chunk)
    return chunk


instance ExactPrint a => ExactPrint (WithHsDocIdentifiers a GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (WithHsDocIdentifiers ds ids) = do
    ds' <- exact ds
    return (WithHsDocIdentifiers ds' ids)

-- ---------------------------------------------------------------------

instance ExactPrint (HsDecl GhcPs) where
  getAnnotationEntry (TyClD      _ _) = NoEntryVal
  getAnnotationEntry (InstD      _ _) = NoEntryVal
  getAnnotationEntry (DerivD     _ _) = NoEntryVal
  getAnnotationEntry (ValD       _ _) = NoEntryVal
  getAnnotationEntry (SigD       _ _) = NoEntryVal
  getAnnotationEntry (KindSigD   _ _) = NoEntryVal
  getAnnotationEntry (DefD       _ _) = NoEntryVal
  getAnnotationEntry (ForD       _ _) = NoEntryVal
  getAnnotationEntry (WarningD   _ _) = NoEntryVal
  getAnnotationEntry (AnnD       _ _) = NoEntryVal
  getAnnotationEntry (RuleD      _ _) = NoEntryVal
  getAnnotationEntry (SpliceD    _ _) = NoEntryVal
  getAnnotationEntry (DocD       _ _) = NoEntryVal
  getAnnotationEntry (RoleAnnotD _ _) = NoEntryVal

  -- We do not recurse, the generic traversal using this feature
  -- should do that for us.
  setAnnotationAnchor d _ _ _ = d

  exact (TyClD       x d) = TyClD       x <$> markAnnotated d
  exact (InstD       x d) = InstD       x <$> markAnnotated d
  exact (DerivD      x d) = DerivD      x <$> markAnnotated d
  exact (ValD        x d) = ValD        x <$> markAnnotated d
  exact (SigD        x d) = SigD        x <$> markAnnotated d
  exact (KindSigD    x d) = KindSigD    x <$> markAnnotated d
  exact (DefD        x d) = DefD        x <$> markAnnotated d
  exact (ForD        x d) = ForD        x <$> markAnnotated d
  exact (WarningD    x d) = WarningD    x <$> markAnnotated d
  exact (AnnD        x d) = AnnD        x <$> markAnnotated d
  exact (RuleD       x d) = RuleD       x <$> markAnnotated d
  exact (SpliceD     x d) = SpliceD     x <$> markAnnotated d
  exact (DocD        x d) = DocD        x <$> markAnnotated d
  exact (RoleAnnotD  x d) = RoleAnnotD  x <$> markAnnotated d

-- ---------------------------------------------------------------------

instance ExactPrint (InstDecl GhcPs) where
  getAnnotationEntry (ClsInstD     _ _) = NoEntryVal
  getAnnotationEntry (DataFamInstD _ _) = NoEntryVal
  getAnnotationEntry (TyFamInstD   _ _) = NoEntryVal

  setAnnotationAnchor d _ _ _ = d


  exact (ClsInstD     a  cid) = do
    cid' <- markAnnotated cid
    return (ClsInstD     a  cid')
  exact (DataFamInstD a decl) = do
    decl' <- markAnnotated decl
    return (DataFamInstD a decl')
  exact (TyFamInstD a eqn) = do
    eqn' <- markAnnotated eqn
    return (TyFamInstD a eqn')

-- ---------------------------------------------------------------------

instance ExactPrint (DataFamInstDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact d = do
    d' <- exactDataFamInstDecl d
    return d'

-- ---------------------------------------------------------------------

exactDataFamInstDecl :: (Monad m, Monoid w)
                     => DataFamInstDecl GhcPs
                     -> EP w m (DataFamInstDecl GhcPs)
exactDataFamInstDecl
  (DataFamInstDecl (FamEqn { feqn_ext    = (ops, cps, eq)
                           , feqn_tycon  = tycon
                           , feqn_bndrs  = bndrs
                           , feqn_pats   = pats
                           , feqn_fixity = fixity
                           , feqn_rhs    = defn })) = do
    ((ops', cps'), tycon', bndrs', pats', defn') <- exactDataDefn pp_hdr defn
    return
      (DataFamInstDecl ( FamEqn { feqn_ext    = (ops', cps', eq)
                                , feqn_tycon  = tycon'
                                , feqn_bndrs  = bndrs'
                                , feqn_pats   = pats'
                                , feqn_fixity = fixity
                                , feqn_rhs    = defn' }))
                    `debug` ("exactDataFamInstDecl: defn' derivs:" ++ showAst (dd_derivs defn'))
  where
    pp_hdr :: (Monad m, Monoid w)
           => Maybe (LHsContext GhcPs)
           -> EP w m ( ([EpToken "("], [EpToken ")"] )
                     , LocatedN RdrName
                     , HsOuterTyVarBndrs () GhcPs
                     , HsFamEqnPats GhcPs
                     , Maybe (LHsContext GhcPs))
    pp_hdr mctxt = exactHsFamInstLHS ops cps tycon bndrs pats fixity mctxt

-- ---------------------------------------------------------------------

instance ExactPrint (DerivDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (DerivDecl (mw, (td,ti)) typ ms mov) = do
    td' <- markEpToken td
    ms' <- mapM markAnnotated ms
    ti' <- markEpToken ti
    mw' <- mapM markAnnotated mw
    mov' <- mapM markAnnotated mov
    typ' <- markAnnotated typ
    return (DerivDecl (mw', (td',ti')) typ' ms' mov')

-- ---------------------------------------------------------------------

instance ExactPrint (ForeignDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (ForeignImport (tf,ti,td) mods n ty fimport) = do
    mods' <- mapM markAnnotated mods
    tf' <- markEpToken tf
    ti' <- markEpToken ti

    fimport' <- markAnnotated fimport

    n' <- markAnnotated n
    td' <- markEpUniToken td
    ty' <- markAnnotated ty
    return (ForeignImport (tf',ti',td') mods' n' ty' fimport')

  exact (ForeignExport (tf,te,td) mods n ty fexport) = do
    mods' <- mapM markAnnotated mods
    tf' <- markEpToken tf
    te' <- markEpToken te
    fexport' <- markAnnotated fexport
    n' <- markAnnotated n
    td' <- markEpUniToken td
    ty' <- markAnnotated ty
    return (ForeignExport (tf',te',td') mods' n' ty' fexport')

-- ---------------------------------------------------------------------

instance ExactPrint (ForeignImport GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (CImport (L ls src) cconv safety@(L l _) mh imp) = do
    cconv' <- markAnnotated cconv
    safety' <- if notDodgyE (entry l)
        then markAnnotated safety
        else return safety
    ls' <- if notDodgyE (entry ls)
        then markExternalSourceTextA ls src ""
        else return ls
    return (CImport (L ls' src) cconv' safety' mh imp)

-- ---------------------------------------------------------------------

instance ExactPrint (ForeignExport GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (CExport (L ls src) spec) = do
    debugM $ "CExport starting"
    spec' <- markAnnotated spec
    ls' <- if notDodgyE (entry ls)
        then markExternalSourceTextA ls src ""
        else return ls
    return (CExport (L ls' src) spec')

-- ---------------------------------------------------------------------

instance ExactPrint CExportSpec where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (CExportStatic lbl cconv) = do
    debugM $ "CExportStatic starting"
    cconv' <- markAnnotated cconv
    return (CExportStatic lbl cconv')

-- ---------------------------------------------------------------------

instance ExactPrint Safety where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact = withPpr

-- ---------------------------------------------------------------------

instance ExactPrint CCallConv where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact = withPpr

-- ---------------------------------------------------------------------

instance ExactPrint (WarnDecls GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (Warnings ((o,c),src) warns) = do
    o' <- markAnnOpen'' o src "{-# WARNING" -- Note: might be {-# DEPRECATED
    warns' <- mapM markAnnotated warns
    c' <- markEpToken c
    return (Warnings ((o',c'),src) warns')

-- ---------------------------------------------------------------------

instance ExactPrint (WarnDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (Warning (o,c) ns_spec lns (WarningTxt src mb_cat ls )) = do
    mb_cat' <- markAnnotated mb_cat
    ns_spec' <- exactNsSpec ns_spec
    lns' <- mapM markAnnotated lns
    o' <- markEpToken o
    ls' <- mapM markAnnotated ls
    c' <- markEpToken c
    return (Warning (o',c') ns_spec' lns' (WarningTxt src mb_cat' ls'))

  exact (Warning (o,c) ns_spec lns (DeprecatedTxt src ls)) = do
    ns_spec' <- exactNsSpec ns_spec
    lns' <- mapM markAnnotated lns
    o' <- markEpToken o
    ls' <- mapM markAnnotated ls
    c' <- markEpToken c
    return (Warning (o',c') ns_spec' lns' (DeprecatedTxt src ls'))

exactNsSpec :: (Monad m, Monoid w) => NamespaceSpecifier GhcPs -> EP w m (NamespaceSpecifier GhcPs)
exactNsSpec (NoNamespaceSpecifier x) = pure (NoNamespaceSpecifier x)
exactNsSpec (TypeNamespaceSpecifier type_) = do
  type_' <- markEpToken type_
  pure (TypeNamespaceSpecifier type_')
exactNsSpec (DataNamespaceSpecifier data_) = do
  data_' <- markEpToken data_
  pure (DataNamespaceSpecifier data_')

-- ---------------------------------------------------------------------

instance ExactPrint (StringLiteral GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact sLit = do
    let fstStr = sl_fs sLit
        srcTxt = stringLitSourceText sLit
    printSourceTextAA srcTxt (show (unpackHText fstStr))
    return (StringLiteral srcTxt fstStr)

-- ---------------------------------------------------------------------

instance ExactPrint FastString where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  -- TODO: https://ghc.haskell.org/trac/ghc/ticket/10313 applies.
  -- exact fs = printStringAdvance (show fs)
  exact fs = printStringAdvance (unpackFS fs) >> return fs

-- ---------------------------------------------------------------------

instance ExactPrint (RuleDecls GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (HsRules ((o,c), src) rules) = do
    o' <-
      case src of
        NoSourceText      -> printStringAtAA o "{-# RULES"
        SourceText srcTxt -> printStringAtAA o (unpackFS srcTxt)
    rules' <- mapM markAnnotated rules
    c' <- markEpToken c
    return (HsRules ((o',c'),src) rules')

-- ---------------------------------------------------------------------

instance ExactPrint (RuleDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsRule ((ann_act, ann_eq),nsrc) (L ln n) act bndrs lhs rhs) = do
    (L ln' _) <- markAnnotated (L ln (nsrc, n))
    ann_act' <- markActivation ann_act act
    bndrs' <- markAnnotated bndrs
    lhs' <- markAnnotated lhs
    ann_eq' <- markEpToken ann_eq
    rhs' <- markAnnotated rhs
    return (HsRule ((ann_act', ann_eq'),nsrc) (L ln' n) act bndrs' lhs' rhs')

markActivation :: (Monad m, Monoid w)
  => ActivationAnn -> ActivationGhc -> EP w m ActivationAnn
markActivation (ActivationAnn o src c t v) act = do
  case act of
    ActiveBefore phase -> do
      o' <- markEpToken o --  '['
      t' <- mapM markEpToken t -- ~
      v' <- mapM (\val -> printStringAtAA val (toSourceTextWithSuffix src (show phase) "")) v
      c' <- markEpToken c -- ']'
      return (ActivationAnn o' src c' t' v')
    ActiveAfter phase -> do
      o' <- markEpToken o --  '['
      v' <- mapM (\val -> printStringAtAA val (toSourceTextWithSuffix src (show phase) "")) v
      c' <- markEpToken c -- ']'
      return (ActivationAnn o' src c' t v')
    NeverActive -> do
      o' <- markEpToken o --  '['
      t' <- mapM markEpToken t -- ~
      c' <- markEpToken c -- ']'
      return (ActivationAnn o' src c' t' v)

    -- Other activations don't have corresponding source syntax
    _ -> return (ActivationAnn o src c t v)

-- ---------------------------------------------------------------------

instance ExactPrint (SpliceDecl GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (SpliceDecl x splice flag) = do
    splice' <- markAnnotated splice
    return (SpliceDecl x splice' flag)

-- ---------------------------------------------------------------------

instance ExactPrint (DocDecl GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  -- We print these as plain comments instead, do a NOP here.
  exact v = return v

-- ---------------------------------------------------------------------

instance ExactPrint (RoleAnnotDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (RoleAnnotDecl (tt,tr) ltycon roles) = do
    tt' <- markEpToken tt
    tr' <- markEpToken tr
    ltycon' <- markAnnotated ltycon
    let markRole (L l (Just r)) = do
          (L l' r') <- markAnnotated (L l r)
          return (L l' (Just r'))
        markRole (L l Nothing) = do
          e' <- printStringAtAA  (entry l) "_"
          return (L (l { entry = e'}) Nothing)
    roles' <- mapM markRole roles
    return (RoleAnnotDecl (tt',tr') ltycon' roles')

-- ---------------------------------------------------------------------

instance ExactPrint Role where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact = withPpr

-- ---------------------------------------------------------------------

instance ExactPrint (RuleBndrs GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (RuleBndrs an0 mtybndrs termbndrs) = do
    (an2, mtybndrs') <-
      case mtybndrs of
        Nothing -> return (an0, Nothing)
        Just bndrs -> do
          an1 <- markLensFun an0 lrb_tyanns_fst (traverse markEpUniToken) -- AnnForall
          bndrs' <- mapM markAnnotated bndrs
          an2 <- markLensFun an1 lrb_tyanns_snd (traverse markEpToken) -- AnnDot
          return (an2, Just bndrs')

    an3 <- markLensFun an2 lrb_tmanns_fst (traverse markEpUniToken) -- AnnForall
    termbndrs' <- mapM markAnnotated termbndrs
    an4 <- markLensFun an3 lrb_tmanns_snd (traverse markEpToken) -- AnnDot
    return (RuleBndrs an4 mtybndrs' termbndrs')

-- ---------------------------------------------------------------------

instance ExactPrint (RuleBndr GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (RuleBndr x ln) = do
    ln' <- markAnnotated ln
    return (RuleBndr x ln')
  exact (RuleBndrSig (AnnTyVarBndr os cs ap dc) ln (HsPS x ty)) = do
    os' <- markEpaLocationAll os "("
    ln' <- markAnnotated ln
    dc' <- markEpUniToken dc
    ty' <- markAnnotated ty
    cs' <- markEpaLocationAll cs ")"
    return (RuleBndrSig (AnnTyVarBndr os' cs' ap dc') ln' (HsPS x ty'))

-- ---------------------------------------------------------------------

instance (ExactPrint body) => ExactPrint (FamEqn GhcPs body) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor fe _ _ _s = fe
  exact (FamEqn { feqn_ext    = (ops, cps, eq)
                , feqn_tycon  = tycon
                , feqn_bndrs  = bndrs
                , feqn_pats   = pats
                , feqn_fixity = fixity
                , feqn_rhs    = rhs }) = do
    ((ops', cps'), tycon', bndrs', pats',_) <- exactHsFamInstLHS ops cps tycon bndrs pats fixity Nothing
    eq' <- markEpToken eq
    rhs' <- markAnnotated rhs
    return (FamEqn { feqn_ext    = (ops', cps', eq')
                   , feqn_tycon  = tycon'
                   , feqn_bndrs  = bndrs'
                   , feqn_pats   = pats'
                   , feqn_fixity = fixity
                   , feqn_rhs    = rhs' })

-- ---------------------------------------------------------------------

exactHsFamInstLHS ::
      (Monad m, Monoid w)
   => [EpToken "("]
   -> [EpToken ")"]
   -> LocatedN RdrName
   -> HsOuterTyVarBndrs () GhcPs
   -> HsFamEqnPats GhcPs
   -> LexicalFixity
   -> Maybe (LHsContext GhcPs)
   -> EP w m ( ([EpToken "("], [EpToken ")"])
             , LocatedN RdrName
             , HsOuterTyVarBndrs () GhcPs
             , HsFamEqnPats GhcPs, Maybe (LHsContext GhcPs))
exactHsFamInstLHS ops cps thing bndrs typats fixity mb_ctxt = do
  -- TODO:AZ: do these ans exist? They are in the binders now
  bndrs' <- markAnnotated bndrs
  mb_ctxt' <- markAnnotated mb_ctxt
  (ops', cps', thing', typats') <- exact_pats ops cps typats
  return ((ops', cps'), thing', bndrs', typats', mb_ctxt')
  where
    exact_pats :: (Monad m, Monoid w)
      => [EpToken "("] -> [EpToken ")"] -> HsFamEqnPats GhcPs
      -> EP w m ([EpToken "("], [EpToken ")"], LocatedN RdrName, HsFamEqnPats GhcPs)
    exact_pats ops1 cps1 (patl:patr:pats)
      | Infix <- fixity
      = let exact_op_app = do
              ops' <- mapM markEpToken ops1
              patl' <- markAnnotated patl
              thing' <- markAnnotated thing
              patr' <- markAnnotated patr
              cps' <- mapM markEpToken cps1
              return (ops', cps', thing', [patl',patr'])
        in case pats of
             [] -> exact_op_app
             _  -> do
               (ops', cps', thing', p) <- exact_op_app
               pats' <- mapM markAnnotated pats
               return (ops', cps', thing', p++pats')

    exact_pats ops0 cps0 pats = do
      ops' <- mapM markEpToken ops0
      thing' <- markAnnotated thing
      pats' <- mapM markAnnotated pats
      cps' <- mapM markEpToken cps0
      return (ops', cps', thing', pats')

-- ---------------------------------------------------------------------

instance (ExactPrint tm, ExactPrint ty, Outputable tm, Outputable ty)
     =>  ExactPrint (HsArg GhcPs tm ty) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsValArg x tm) = do
      tm' <- markAnnotated tm
      return (HsValArg x tm')
  exact (HsTypeArg at ty) = do
      at' <- markEpToken at
      ty' <- markAnnotated ty
      return (HsTypeArg at' ty')
  exact x@(HsArgPar _sp)    = withPpr x -- Does not appear in original source

-- ---------------------------------------------------------------------
-- Manage a located list of items that may have layout

data List t a
  = List {
      _li_ann :: AnnList,
      _li_items :: t a
  }

instance (ExactPrint a, Typeable t, Traversable t) => ExactPrint (List t a) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (List an ls) = do
    (an',  ls') <- markAnnListA an $ mapM markAnnotated ls
    return (List an' ls')

-- ---------------------------------------------------------------------

instance ExactPrint (ClsInstDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (ClsInstDecl { cid_ext = (mbWarn, AnnClsInstDecl i w ann_list)
                     , cid_poly_ty = inst_ty
                     , cid_decls = L ld decls
                     , cid_overlap_mode = mbOverlap
                     , cid_modifiers = mods })
      = do
          (mbWarn', i', w', mbOverlap', inst_ty', mods') <- top_matter
          (L ld' (List ann_list' decls')) <- markAnnotated (L ld (List ann_list decls))
          return (ClsInstDecl { cid_ext = (mbWarn', AnnClsInstDecl i' w' ann_list')
                              , cid_poly_ty = inst_ty'
                              , cid_decls = L ld' decls'
                              , cid_overlap_mode = mbOverlap'
                              , cid_modifiers = mods' })
      where
        top_matter = do
          mods' <- mapM markAnnotated mods
          i' <- markEpToken i
          mw <- mapM markAnnotated mbWarn
          mo <- mapM markAnnotated mbOverlap
          it <- markAnnotated inst_ty
          w' <- markEpToken w -- Optional
          return (mw, i', w', mo, it, mods')

-- ---------------------------------------------------------------------

instance ExactPrint (TyFamInstDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact d@(TyFamInstDecl { tfid_xtn = (tt,ti), tfid_eqn = eqn }) = do
    tt' <- markEpToken tt
    ti' <- markEpToken ti
    eqn' <- markAnnotated eqn
    return (d { tfid_xtn = (tt',ti'), tfid_eqn = eqn' })

-- ---------------------------------------------------------------------

instance ExactPrint (OverlapMode GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  -- NOTE: NoOverlap is only used in the typechecker
  exact (NoOverlap (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# NO_OVERLAP"
    c' <- markEpToken c
    return (NoOverlap (src, AnnOverlap o' c'))

  exact (Overlappable (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# OVERLAPPABLE"
    c' <- markEpToken c
    return (Overlappable (src, AnnOverlap o' c'))

  exact (Overlapping (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# OVERLAPPING"
    c' <- markEpToken c
    return (Overlapping (src, AnnOverlap o' c'))

  exact (Overlaps (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# OVERLAPS"
    c' <- markEpToken c
    return (Overlaps (src, AnnOverlap o' c'))

  exact (Incoherent (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# INCOHERENT"
    c' <- markEpToken c
    return (Incoherent (src, AnnOverlap o' c'))

  exact (NonCanonical (src, AnnOverlap o c)) = do
    o' <- markAnnOpen'' o src "{-# INCOHERENT"
    c' <- markEpToken c
    return (Incoherent (src, AnnOverlap o' c'))

-- ---------------------------------------------------------------------

instance ExactPrint (HsBind GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (FunBind x fid matches) = do
    matches' <- markAnnotated matches
    let
      fun_id' = case unLoc (mg_alts matches') of
        [] -> fid
        (L _ m:_) -> case m_ctxt m of
          FunRhs f _ _ _ -> f
          _ -> fid
    return (FunBind x fun_id' matches')

  exact (PatBind x pat q grhss) = do
    q' <- mapM markAnnotated q
    pat' <- markAnnotated pat
    grhss' <- markAnnotated grhss
    return (PatBind x pat' q' grhss')
  exact (PatSynBind x bind) = do
    bind' <- markAnnotated bind
    return (PatSynBind x bind')

  exact x = error $ "HsBind: exact for " ++ showAst x

-- ---------------------------------------------------------------------

instance ExactPrint (PatSynBind GhcPs GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (PSB{ psb_ext = AnnPSB ap al ae aw
            , psb_id = psyn, psb_args = details
            , psb_def = pat
            , psb_dir = dir }) = do
    ap' <- markEpToken ap
    (psyn', details') <-
      case details of
        InfixCon x v1 v2 -> do
          v1' <- markAnnotated v1
          psyn' <- markAnnotated psyn
          v2' <- markAnnotated v2
          return (psyn', InfixCon x v1' v2')
        PrefixCon x vs -> do
          psyn' <- markAnnotated psyn
          vs' <- mapM markAnnotated vs
          return (psyn', PrefixCon x vs')
        RecCon (ao,ac) vs -> do
          psyn' <- markAnnotated psyn
          ao' <- markEpToken ao
          vs' <- markAnnotated vs
          ac' <- markEpToken ac
          return (psyn', RecCon (ao',ac') vs')

    (al', ae', pat', dir', aw') <-
      case dir of
        Unidirectional           -> do
          al' <- mapM markEpUniToken al
          pat' <- markAnnotated pat
          return (al', ae, pat', dir, aw)
        ImplicitBidirectional    -> do
          ae' <- mapM markEpToken ae
          pat' <- markAnnotated pat
          return (al, ae', pat', dir, aw)
        ExplicitBidirectional mg -> do
          al' <- mapM markEpUniToken al
          pat' <- markAnnotated pat
          aw' <- mapM markEpToken aw
          mg' <- markAnnotated mg
          return (al', ae, pat', ExplicitBidirectional mg', aw')

    return (PSB{ psb_ext = AnnPSB ap' al' ae' aw'
               , psb_id = psyn', psb_args = details'
               , psb_def = pat'
               , psb_dir = dir' })


-- ---------------------------------------------------------------------

instance ExactPrint (RecordPatSynField GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (RecordPatSynField f v) = do
      f' <- markAnnotated f
      return (RecordPatSynField f' v)

-- ---------------------------------------------------------------------

instance ExactPrint (Match GhcPs (LocatedA (HsCmd GhcPs))) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (Match an mctxt pats grhss) =
    exactMatch (Match an mctxt pats grhss)

-- -------------------------------------

instance ExactPrint (Match GhcPs (LocatedA (HsExpr GhcPs))) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (Match an mctxt pats grhss) =
    exactMatch (Match an mctxt pats grhss)

-- ---------------------------------------------------------------------

exactMatch :: (Monad m, Monoid w, ExactPrint (GRHSs GhcPs body))
           => (Match GhcPs body) -> EP w m (Match GhcPs body)
exactMatch (Match an mctxt pats grhss) = do

  debugM $ "exact Match entered"

  (mctxt', pats') <-
    case mctxt of
      FunRhs fun fixity strictness (AnnFunRhs strict opens closes) -> do
        debugM $ "exact Match FunRhs:" ++ showPprUnsafe fun
        strict' <- markEpToken strict
        case fixity of
          Prefix -> do
            epTokensToComments "(" opens
            epTokensToComments ")" closes
            fun' <- markAnnotated fun
            pats' <- markAnnotated pats
            return (FunRhs fun' fixity strictness (AnnFunRhs strict' [] []), pats')
          Infix ->
            case pats of
              L l (p1:p2:rest)
                | null rest -> do
                    p1'  <- markAnnotated p1
                    fun' <- markAnnotated fun
                    p2'  <- markAnnotated p2
                    return (FunRhs fun' fixity strictness (AnnFunRhs strict' [] []), L l [p1',p2'])
                | otherwise -> do
                    opens' <- markEpToken1 opens
                    p1'  <- markAnnotated p1
                    fun' <- markAnnotated fun
                    p2'  <- markAnnotated p2
                    closes' <- markEpToken1 closes
                    rest' <- mapM markAnnotated rest
                    return (FunRhs fun' fixity strictness (AnnFunRhs strict' opens' closes'), L l (p1':p2':rest'))
              _ -> panic "FunRhs"

      LamAlt v -> do
        pats' <- (mapM . mapM) markAnnotated pats
        return (LamAlt v, pats')

      CaseAlt -> do
        pats' <- (mapM . mapM) markAnnotated pats
        return (CaseAlt, pats')

      _ -> do
        mctxt' <- withPpr mctxt
        return (mctxt', pats)

  grhss' <- markAnnotated grhss

  return (Match an mctxt' pats' grhss')

-- ---------------------------------------------------------------------

instance ExactPrint (GRHSs GhcPs (LocatedA (HsExpr GhcPs))) where
  getAnnotationEntry (GRHSs _ _ _) = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (GRHSs cs grhss binds) = do
    addCommentsA $ priorComments cs
    addCommentsA $ getFollowingComments cs
    grhss' <- markAnnotated grhss
    binds' <- markAnnotated binds
    -- The comments will be added back as they are printed
    return (GRHSs emptyComments grhss' binds')


instance ExactPrint (GRHSs GhcPs (LocatedA (HsCmd GhcPs))) where
  getAnnotationEntry (GRHSs _ _ _) = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (GRHSs cs grhss binds) = do
    addCommentsA $ priorComments cs
    addCommentsA $ getFollowingComments cs
    grhss' <- markAnnotated grhss
    binds' <- markAnnotated binds
    -- The comments will be added back as they are printed
    return (GRHSs emptyComments grhss' binds')

-- ---------------------------------------------------------------------

instance ExactPrint (HsLocalBinds GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsValBinds w valbinds) = do
    w' <- markEpToken w -- 'where'
    valbinds' <- markAnnotated valbinds
    return (HsValBinds w' valbinds')

  exact (HsIPBinds w bs) = do
    w' <- markEpToken w
    bs' <- markAnnotated bs
    return (HsIPBinds w' bs')
  exact b@(EmptyLocalBinds _) = return b


-- ---------------------------------------------------------------------
instance ExactPrint (HsValBindsLR GhcPs GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (ValBinds an bs) = do
    (an', bs') <- markAnnListA an $ mapM markAnnotated bs
    return (ValBinds an' bs')
  exact (XValBindsLR _) = panic "XValBindsLR"

instance ExactPrint (ValBind GhcPs GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (VbBind b) = VbBind <$> markAnnotated b
  exact (VbSig  s) = VbSig  <$> markAnnotated s

-- ---------------------------------------------------------------------

instance ExactPrint (HsIPBinds GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (IPBinds an binds) = do
    (an1,binds') <- markAnnListA an $ mapM markAnnotated binds
    return (IPBinds an1 binds')

-- ---------------------------------------------------------------------

instance ExactPrint (IPBind GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (IPBind an lr rhs) = do
    lr' <- markAnnotated lr
    an0 <- markEpToken an
    rhs' <- markAnnotated rhs
    return (IPBind an0 lr' rhs')


-- ---------------------------------------------------------------------

instance ExactPrint HsIPName where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact i@(HsIPName fs) = printStringAdvanceA ("?" ++ (unpackHText fs)) >> return i

-- ---------------------------------------------------------------------

instance ExactPrint (Sig GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (TypeSig (AnnSig dc mp md) mods vars ty)  = do
    mods' <- mapM markAnnotated mods
    (dc', vars', ty') <- exactVarSig dc vars ty
    return (TypeSig (AnnSig dc' mp md) mods' vars' ty')

  exact (PatSynSig (AnnSig dc mp md) lns typ) = do
    mp' <- mapM markEpToken mp
    lns' <- mapM markAnnotated lns
    dc' <- markEpUniToken dc
    typ' <- markAnnotated typ
    return (PatSynSig (AnnSig dc' mp' md) lns' typ')

  exact (ClassOpSig (AnnSig dc mp md) is_deflt vars ty)
    | is_deflt  = do
        md' <- mapM markEpToken md
        (dc', vars',ty') <- exactVarSig dc vars ty
        return (ClassOpSig (AnnSig dc' mp md') is_deflt vars' ty')
    | otherwise = do
        (dc', vars',ty') <- exactVarSig dc vars ty
        return (ClassOpSig (AnnSig dc' mp md) is_deflt vars' ty')

  exact (FixSig ((af, ma),src) (FixitySig _ ns names (Fixity v fdir))) = do
    let fixstr = case fdir of
         InfixL -> "infixl"
         InfixR -> "infixr"
         InfixN -> "infix"
    af' <- printStringAtAA af fixstr
    ma' <- mapM (\l -> printStringAtAA l (sourceTextToString src (show v))) ma
    ns' <- markAnnotated ns
    names' <- mapM markAnnotated names
    return (FixSig ((af',ma'),src) (FixitySig noExtField ns' names' (Fixity v fdir)))

  exact (InlineSig (o,c,act) ln inl) = do
    o' <- markAnnOpen'' o (inlinePragmaSource inl) "{-# INLINE"
    act' <- markActivation act (inlinePragmaActivation inl)
    ln' <- markAnnotated ln
    c' <- markEpToken c
    return (InlineSig (o', c', act') ln' inl)

  exact (SpecSig (AnnSpecSig o c dc act) ln typs inl) = do
    o' <- markAnnOpen'' o (inlinePragmaSource inl) "{-# SPECIALISE" -- Note: may be {-# SPECIALISE_INLINE
    act' <- markActivation act (inlinePragmaActivation inl)
    ln' <- markAnnotated ln
    dc' <- traverse markEpUniToken dc
    typs' <- mapM markAnnotated typs
    c' <- markEpToken c
    return (SpecSig (AnnSpecSig o' c' dc' act') ln' typs' inl)

  exact (SpecSigE (AnnSpecSig o c dc act) bndrs expr inl) = do
    o' <- markAnnOpen'' o (inlinePragmaSource inl) "{-# SPECIALISE" -- Note: may be {-# SPECIALISE_INLINE
    act' <- markActivation act (inlinePragmaActivation inl)
    bndrs' <- markAnnotated bndrs
    expr' <- markAnnotated expr
    c' <- markEpToken c
    return (SpecSigE (AnnSpecSig o' c' dc act') bndrs' expr' inl)

  exact (SpecInstSig ((o,i,c),src) typ) = do
    o' <- markAnnOpen'' o src "{-# SPECIALISE"
    i' <- markEpToken i
    typ' <- markAnnotated typ
    c' <- markEpToken c
    return (SpecInstSig ((o',i',c'),src) typ')

  exact (MinimalSig ((o,c),src) formula) = do
    o' <- markAnnOpen'' o src "{-# MINIMAL"
    formula' <- markAnnotated formula
    c' <- markEpToken c
    return (MinimalSig ((o',c'),src) formula')

  exact (SCCFunSig ((o,c),src) ln ml) = do
    o' <- markAnnOpen'' o src "{-# SCC"
    ln' <- markAnnotated ln
    ml' <- markAnnotated ml
    c' <- markEpToken c
    return (SCCFunSig ((o',c'),src) ln' ml')

  exact (CompleteMatchSig ((o,md,c),src) cs mty) = do
    o' <- markAnnOpen'' o src "{-# COMPLETE"
    cs' <- mapM markAnnotated cs
    (md', mty') <-
      case mty of
        Nothing -> return (md, mty)
        Just ty -> do
          md' <- mapM markEpUniToken md
          ty' <- markAnnotated ty
          return (md', Just ty')
    c' <- markEpToken c
    return (CompleteMatchSig ((o',md',c'),src) cs' mty')

-- ---------------------------------------------------------------------

instance ExactPrint (NamespaceSpecifier GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (NoNamespaceSpecifier x) = return (NoNamespaceSpecifier x)
  exact (TypeNamespaceSpecifier typeTok) = do
      typeTok' <- markEpToken typeTok
      return (TypeNamespaceSpecifier typeTok')
  exact (DataNamespaceSpecifier dataTok) = do
      dataTok' <- markEpToken dataTok
      return (DataNamespaceSpecifier dataTok')

-- ---------------------------------------------------------------------

exactVarSig :: (Monad m, Monoid w, ExactPrint a)
  => TokDcolon -> [LocatedN RdrName] -> a -> EP w m (TokDcolon, [LocatedN RdrName], a)
exactVarSig dc vars ty = do
  vars' <- mapM markAnnotated vars
  dc' <- markEpUniToken dc
  ty' <- markAnnotated ty
  return (dc', vars', ty')

-- ---------------------------------------------------------------------

instance ExactPrint (StandaloneKindSig GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (StandaloneKindSig (tt,td) vars sig) = do
    tt' <- markEpToken tt
    vars' <- markAnnotated vars
    td' <- markEpUniToken td
    sig' <- markAnnotated sig
    return (StandaloneKindSig (tt',td') vars' sig')

-- ---------------------------------------------------------------------

instance ExactPrint (DefaultDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (DefaultDecl (d,op,cp) mods cl tys) = do
    mods' <- mapM markAnnotated mods
    d' <- markEpToken d
    cl' <- markAnnotated cl
    op' <- markEpToken op
    tys' <- mapM markAnnotated tys
    cp' <- markEpToken cp
    return (DefaultDecl (d',op',cp') mods' cl' tys')

-- ---------------------------------------------------------------------

instance ExactPrint (AnnDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsAnnotation (AnnAnnDecl o c t m, src) prov e) = do
    o' <- markAnnOpen'' o src "{-# ANN"
    (t', m', prov') <-
      case prov of
        (ValueAnnProvenance n) -> do
          n' <- markAnnotated n
          return (t, m, ValueAnnProvenance n')
        (TypeAnnProvenance n) -> do
          t' <- markEpToken t
          n' <- markAnnotated n
          return (t', m, TypeAnnProvenance n')
        ModuleAnnProvenance -> do
          m' <- markEpToken m
          return (t, m', prov)

    e' <- markAnnotated e
    c' <- markEpToken c
    return (HsAnnotation (AnnAnnDecl o' c' t' m',src) prov' e')

-- ---------------------------------------------------------------------

instance ExactPrint (BF.BooleanFormula GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (BF.Var e x)  = do
    x' <- markAnnotated x
    return (BF.Var e x')
  exact (BF.Or e ls)  = do
    ls' <- mapM markAnnotated ls
    return (BF.Or e ls')
  exact (BF.And e ls) = do
    ls' <- mapM markAnnotated ls
    return (BF.And e ls')
  exact (BF.Parens (o,c) x)  = do
    o' <- markEpToken o
    x' <- markAnnotated x
    c' <- markEpToken c
    return (BF.Parens (o',c') x')

-- ---------------------------------------------------------------------

instance (ExactPrint body) => ExactPrint (HsWildCardBndrs GhcPs body) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _= a
  exact (HsWC x ty) = do
    ty' <- markAnnotated ty
    return (HsWC x ty')

-- ---------------------------------------------------------------------

instance ExactPrint (GRHS GhcPs (LocatedA (HsExpr GhcPs))) where
  getAnnotationEntry (GRHS an _ _) = fromAnn an
  setAnnotationAnchor (GRHS an a b) anc ts cs = GRHS (setAnchorEpa an anc ts cs) a b

  exact (GRHS an guards expr) = do
    an0 <- if null guards
             then return an
             else markLensFun' an lga_vbar (\mt -> mapM markEpToken mt)
    guards' <- mapM markAnnotated guards
    -- Mark the matchSeparator for these GRHSs
    an1 <- markLensFun' an0 lga_sep (\s -> case s of
                                       Left  tok -> Left  <$> markEpToken tok
                                       Right tok -> Right <$> markEpUniToken tok)
    expr' <- markAnnotated expr
    return (GRHS an1 guards' expr')

instance ExactPrint (GRHS GhcPs (LocatedA (HsCmd GhcPs))) where
  getAnnotationEntry (GRHS ann _ _) = fromAnn ann
  setAnnotationAnchor (GRHS an a b) anc ts cs = GRHS (setAnchorEpa an anc ts cs) a b

  exact (GRHS an guards expr) = do
    an0 <- markLensFun' an lga_vbar (\mt -> mapM markEpToken mt)
    guards' <- mapM markAnnotated guards
    -- Mark the matchSeparator for these GRHSs
    an1 <- markLensFun' an0 lga_sep (\s -> case s of
                                       Left  tok -> Left  <$> markEpToken tok
                                       Right tok -> Right <$> markEpUniToken tok)
    expr' <- markAnnotated expr
    return (GRHS an1 guards' expr')

-- ---------------------------------------------------------------------

exactHole :: (Monad m, Monoid w) => HoleKind -> EP w m HoleKind
exactHole (HoleVar n) = do
  n' <- markAnnotated n
  return (HoleVar n')
exactHole HoleError =
  -- TODO: Adapt 'HoleError' to include the 'SourceText':
  error "Cannot exact print HoleError"

instance ExactPrint (HsExpr GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _s = a

  exact (HsVar x n) = do
    -- The parser inserts a placeholder value for a record pun rhs. This must be
    -- filtered.
    let pun_RDR = "pun-right-hand-side"
    n' <- if (showPprUnsafe n /= pun_RDR)
      then markAnnotated n
      else return n
    return (HsVar x n')
  exact (HsHole h) = do
    h' <- exactHole h
    return (HsHole h')
  exact x@(HsOverLabel src l) = do
    printStringAdvanceA "#" >> return ()
    case src of
      NoSourceText   -> printStringAdvanceA (unpackHText l)  >> return ()
      SourceText txt -> printStringAdvanceA (unpackFS txt) >> return ()
    return x

  exact x@(HsIPVar _ (HsIPName n))
    = printStringAdvance ("?" ++ unpackHText n) >> return x

  exact x@(HsOverLit _an ol) = do
    case getOverloadedLiteralSourceText $ ol_val ol of
      SourceText s -> printStringAdvance (unpackFS s) >> return ()
      NoSourceText -> withPpr x >> return ()
    return x

  exact (HsLit an lit) = do
    lit' <- withPpr lit
    return (HsLit an lit')

  exact (HsLam an lam_variant mg) = do
    an0 <- markLensFun an lepl_lambda markEpToken
    an1 <- case lam_variant of
             LamSingle -> return an0
             LamCase  -> markLensFun an0 lepl_case (\ml -> mapM (\l -> printStringAtAA l "case") ml)
             LamCases -> markLensFun an0 lepl_case (\ml -> mapM (\l -> printStringAtAA l "cases") ml)
    mg' <- markAnnotated mg
    return (HsLam an1 lam_variant mg')

  exact (HsApp an e1 e2) = do
    p <- getPosP
    debugM $ "HsApp entered. p=" ++ show p
    e1' <- markAnnotated e1
    e2' <- markAnnotated e2
    return (HsApp an e1' e2')
  exact (HsAppType at fun arg) = do
    fun' <- markAnnotated fun
    at' <- markEpToken at
    arg' <- markAnnotated arg
    return (HsAppType at' fun' arg')
  exact (OpApp x e1 e2 e3) = do
    e1' <- markAnnotated e1
    e2' <- markAnnotated e2
    e3' <- markAnnotated e3
    return (OpApp x e1' e2' e3')

  exact (NegApp an e s) = do
    an0 <- markEpToken an
    e' <- markAnnotated e
    return (NegApp an0 e' s)

  exact (HsPar (lpar, rpar) e) = do
    lpar' <- markEpToken lpar
    e' <- markAnnotated e
    debugM $ "HsPar closing paren"
    rpar' <- markEpToken rpar
    debugM $ "HsPar done"
    return (HsPar (lpar', rpar') e')

  exact (SectionL an expr op) = do
    expr' <- markAnnotated expr
    op' <- markAnnotated op
    return (SectionL an expr' op')

  exact (SectionR an op expr) = do
    op' <- markAnnotated op
    expr' <- markAnnotated expr
    return (SectionR an op' expr')

  exact (ExplicitTuple an args b) = do
    an0 <- markOpeningParen an

    args' <- mapM markAnnotated args

    an1 <- markClosingParen an0
    debugM $ "ExplicitTuple done"
    return (ExplicitTuple an1 args' b)

  exact (ExplicitSum an alt arity expr) = do
    an0 <- markLensFun an laesParens markOpeningParen
    an1 <- markLensFun an0 laesBarsBefore (\locs -> mapM markEpToken locs)
    expr' <- markAnnotated expr
    an2 <- markLensFun an1 laesBarsAfter (\locs -> mapM markEpToken locs)
    an3 <- markLensFun an2 laesParens markClosingParen
    return (ExplicitSum an3 alt arity expr')

  exact (HsCase an e alts) = do
    an0 <- markLensFun an lhsCaseAnnCase markEpToken
    e' <- markAnnotated e
    an1 <- markLensFun an0 lhsCaseAnnOf markEpToken
    alts' <- markAnnotated alts
    return (HsCase an1 e' alts')

  exact (HsIf an e1 e2 e3) = do
    an0 <- markLensFun an laiIf markEpToken
    e1' <- markAnnotated e1
    an1 <- markLensFun an0 laiThenSemi (\mt -> mapM markEpToken mt)
    an2 <- markLensFun an1 laiThen markEpToken
    e2' <- markAnnotated e2
    an3 <- markLensFun an2 laiElseSemi (\mt -> mapM markEpToken mt)
    an4 <- markLensFun an3 laiElse markEpToken
    e3' <- markAnnotated e3
    return (HsIf an4 e1' e2' e3')

  exact (HsMultiIf (i,al) (L lm mg)) = do
    i0 <- markEpToken i
    (L lm' (List al' mg')) <- markAnnotated (L lm (List al mg))
    return (HsMultiIf (i0,al') (L lm' mg'))

  exact (HsLet (tkLet, tkIn) binds e) = do
    setLayoutBoth $ do -- Make sure the 'in' gets indented too
      tkLet' <- markEpToken tkLet
      binds' <- markAnnotated binds
      tkIn' <- markEpToken tkIn
      e' <- markAnnotated e
      return (HsLet (tkLet',tkIn') binds' e')

  exact (HsDo an do_or_list_comp stmts) = do
    debugM $ "HsDo"
    (an',stmts') <- exactDo an do_or_list_comp stmts
    return (HsDo an' do_or_list_comp stmts')

  exact (ExplicitList (o,c) es) = do
    debugM $ "ExplicitList start"
    o' <- markEpToken o
    es' <- mapM markAnnotated es
    c' <- markEpToken c
    debugM $ "ExplicitList end"
    return (ExplicitList (o',c') es')
  exact (RecordCon x con_id binds) = do
    con_id' <- markAnnotated con_id
    binds' <- markAnnotated binds
    return (RecordCon x con_id' binds')
  exact (RecordUpd (open, close) expr fields) = do
    expr' <- markAnnotated expr
    open' <- markEpToken open
    fields' <- markAnnotated fields
    close' <- markEpToken close
    return (RecordUpd (open', close') expr' fields')
  exact (HsGetField an expr field) = do
    expr' <- markAnnotated expr
    field' <- markAnnotated field
    return (HsGetField an expr' field')
  exact (HsProjection an flds) = do
    an0 <- markLensFun an lapOpen markEpToken
    flds' <- mapM markAnnotated flds
    an1 <- markLensFun an0 lapClose markEpToken
    return (HsProjection an1 flds')
  exact (ExprWithTySig an expr sig) = do
    expr' <- markAnnotated expr
    an0 <- markEpUniToken an
    sig' <- markAnnotated sig
    return (ExprWithTySig an0 expr' sig')
  exact (ArithSeq (AnnArithSeq o mc dd c) s seqInfo) = do
    o' <- markEpToken o
    (mc', dd', seqInfo') <-
      case seqInfo of
        From e -> do
          e' <- markAnnotated e
          dd' <- markEpToken dd
          return (mc, dd', From e')
        FromTo e1 e2 -> do
          e1' <- markAnnotated e1
          dd' <- markEpToken dd
          e2' <- markAnnotated e2
          return (mc, dd', FromTo e1' e2')
        FromThen e1 e2 -> do
          e1' <- markAnnotated e1
          mc' <- mapM markEpToken mc
          e2' <- markAnnotated e2
          dd' <- markEpToken dd
          return (mc', dd', FromThen e1' e2')
        FromThenTo e1 e2 e3 -> do
          e1' <- markAnnotated e1
          mc' <- mapM markEpToken mc
          e2' <- markAnnotated e2
          dd' <- markEpToken dd
          e3' <- markAnnotated e3
          return (mc', dd', FromThenTo e1' e2' e3')
    c' <- markEpToken c
    return (ArithSeq (AnnArithSeq o' mc' dd' c') s seqInfo')


  exact (HsTypedBracket (o,c) e) = do
    o' <- case o of
      BracketNoE  t -> BracketNoE  <$> markEpToken t
      BracketHasE t -> BracketHasE <$> markEpToken t
    e' <- markAnnotated e
    c' <- markEpToken c
    return (HsTypedBracket (o',c') e')

  exact (HsUntypedBracket a (ExpBr (o,c) e)) = do
    o' <- case o of
      BracketNoE  t -> BracketNoE  <$> markEpUniToken t
      BracketHasE t -> BracketHasE <$> markEpToken t
    e' <- markAnnotated e
    c' <- markEpUniToken c
    return (HsUntypedBracket a (ExpBr (o',c') e'))

  exact (HsUntypedBracket a (PatBr (o,c) e)) = do
    o' <- markEpToken o
    e' <- markAnnotated e
    c' <- markEpUniToken c
    return (HsUntypedBracket a (PatBr (o',c') e'))

  exact (HsUntypedBracket a (DecBrL (o,c, al) (L le e))) = do
    o' <- markEpToken o
    (L le' (List al' e')) <- markAnnotated (L le (List al e))
    c' <- markEpUniToken c
    return (HsUntypedBracket a (DecBrL (o',c',al') (L le' e')))

  exact (HsUntypedBracket a (TypBr (o,c) e)) = do
    o' <- markEpToken o
    e' <- markAnnotated e
    c' <- markEpUniToken c
    return (HsUntypedBracket a (TypBr (o',c') e'))

  exact (HsUntypedBracket a (VarBr an b e)) = do
    (an0, e') <- if b
      then do
        an' <- printStringAtAA an "'"
        e' <- markAnnotated e
        return (an', e')
      else do
        an' <- printStringAtAA an "''"
        e' <- markAnnotated e
        return (an', e')
    return (HsUntypedBracket a (VarBr an0 b e'))

  exact (HsTypedSplice an s)   = do
    s' <- markAnnotated s
    return (HsTypedSplice an s')

  exact (HsUntypedSplice x s) = do
    s' <- markAnnotated s
    return (HsUntypedSplice x s')

  exact (HsProc (pr,r) p c) = do
    debugM $ "HsProc start"
    pr' <- markEpToken pr
    p' <- markAnnotated p
    r' <- markEpUniToken r
    c' <- markAnnotated c
    return (HsProc (pr',r') p' c')

  exact (HsStatic an e) = do
    an0 <- markEpToken an
    e' <- markAnnotated e
    return (HsStatic an0 e')

  exact (HsPragE a prag e) = do
    prag' <- markAnnotated prag
    e' <- markAnnotated e
    return (HsPragE a prag' e')

  exact (HsEmbTy toktype t) = do
    toktype' <- markEpToken toktype
    t' <- markAnnotated t
    return (HsEmbTy toktype' t')

  exact (HsStar tokstar) = do
    tokstar' <- markEpUniToken tokstar
    return (HsStar tokstar')

  exact (HsFunArr _ mult arg res) = do
    (mult', arg') <- markModifiedFunArrOf mult (markAnnotated arg)
    res' <- markAnnotated res
    return (HsFunArr noExtField mult' arg' res')

  exact (HsForAll _ tele body) = do
    tele' <- markAnnotated tele
    body' <- markAnnotated body
    return (HsForAll noExtField tele' body')

  exact (HsQual x ctxt body) = do
    ctxt' <- markAnnotated ctxt
    body' <- markAnnotated body
    return (HsQual x ctxt' body')

  exact (HsQualLit _ (QualLit _ modu (HsQualString src txt))) = do
    modu' <- markAnnotated modu
    printStringAdvanceA "."
    printSourceTextAA src (show txt)
    return (HsQualLit noExtField (QualLit noExtField modu' (HsQualString src txt)))

  exact x = error $ "exact HsExpr for:" ++ showAst x

-- ---------------------------------------------------------------------

exactDo :: (Monad m, Monoid w, ExactPrint a, Typeable t, Traversable t, ExactPrint (LocatedA (t a)))
        => DoAnn -> HsDoFlavour -> LocatedA (t a)
        -> EP w m (DoAnn, LocatedA (t a))
exactDo (an,l) (DoExpr m)    stmts = exactMdo l m "do" >>=
                                   \l0 -> markMaybeDodgyStmts (an,l0) stmts
exactDo (an,l) GhciStmtCtxt  stmts = printStringAtAA l "do" >>=
                                   \l0 -> markMaybeDodgyStmts (an,l0) stmts
exactDo (an,l) (MDoExpr m)   stmts = exactMdo l m  "mdo" >>=
                                   \l0 -> markMaybeDodgyStmts (an,l0) stmts
exactDo (an,l) ListComp      stmts = markMaybeDodgyStmts (an,l) stmts
exactDo (an,l) MonadComp     stmts = markMaybeDodgyStmts (an,l) stmts

exactMdo :: (Monad m, Monoid w)
  => EpaLocation -> Maybe HsModuleName -> String -> EP w m EpaLocation
-- exactMdo an Nothing            kw = markLensFun an lal_rest (\l -> printStringAtAA l kw)
exactMdo l Nothing            kw = printStringAtAA l kw
exactMdo l (Just module_name) kw = printStringAtAA l n
    where
      n = (hsModuleNameString module_name) ++ "." ++ kw

markMaybeDodgyStmts :: (Monad m, Monoid w, Typeable t, Traversable t, ExactPrint a, ExactPrint (LocatedA (t a)))
  => DoAnn -> LocatedA (t a) -> EP w m (DoAnn, LocatedA (t a))
markMaybeDodgyStmts (an,l) s@(L ls stmts) =
  if notDodgy s
    then do
      (an0,L ls' stmts') <- case an of
        Left (o,c) -> do
          o' <- markEpToken o
          r <- markAnnotated (L ls stmts)
          c' <- markEpToken c
          return (Left (o',c'), r)
        Right an' -> do
         L ls' (List an'' stmts'') <- markAnnotated (L ls (List an' stmts))
         -- (an'',r') <- markAnnListA an' $ markAnnotated stmts
         return (Right an'', L ls' stmts'')
      return ((an0, l), L ls' stmts')
    else return ((an, l), L ls stmts)

notDodgy :: GenLocated (EpAnn ann) a -> Bool
notDodgy (L (EpAnn anc _ _) _) = notDodgyE anc

notDodgyE :: EpaLocation -> Bool
notDodgyE anc =
  case anc of
    EpaSpan s -> isGoodSrcSpan s
    EpaDelta{} -> True

-- ---------------------------------------------------------------------
instance ExactPrint (HsPragE GhcPs) where
  getAnnotationEntry HsPragSCC{}  = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsPragSCC (AnnPragSCC o c l1,st) sl) = do
    o' <- markAnnOpen'' o st  "{-# SCC"
    l1' <- printStringAtAA l1 (sourceTextToString (stringLitSourceText sl) (unpackHText $ sl_fs sl))
    c' <- markEpToken c
    return (HsPragSCC (AnnPragSCC o' c' l1',st) sl)

instance ExactPrint (HsTypedSplice GhcPs) where
  getAnnotationEntry _ = NoEntryVal

  setAnnotationAnchor a _ _ _ = a

  exact (HsTypedSpliceExpr an e) = do
    an0 <- markEpToken an
    e' <- markAnnotated e
    return (HsTypedSpliceExpr an0 e')


-- ---------------------------------------------------------------------

instance ExactPrint (HsUntypedSplice GhcPs) where
  getAnnotationEntry _ = NoEntryVal

  setAnnotationAnchor a _ _  _= a

  exact (HsUntypedSpliceExpr an e) = do
    an0 <- markEpToken an
    e' <- markAnnotated e
    return (HsUntypedSpliceExpr an0 e')

  exact (HsQuasiQuote an q (L l fs)) = do
    -- The quasiquote string does not honour layout offsets. Store
    -- the colOffset for now.
    -- TODO: use local?
    oldOffset <- getLayoutOffsetP
    pMarkLayout <- queryLayoutStack <$> gets pLayout
    unless pMarkLayout $ setLayoutOffsetP 0
    printStringAdvance
            -- Note: Lexer.x does not provide unicode alternative. 2017-02-26
            ("[" ++ (showPprUnsafe q) ++ "|" ++ (unpackHText fs) ++ "|]")
    unless pMarkLayout $ setLayoutOffsetP oldOffset
    return (HsQuasiQuote an q (L l fs))

-- ---------------------------------------------------------------------

instance (Typeable body,
          Anno (Match GhcPs (LocatedA (body GhcPs))) ~ SrcSpanAnnA,
          Anno [GenLocated SrcSpanAnnA (Match GhcPs (LocatedA (body GhcPs)))] ~ SrcSpanAnnA,
          ExactPrint (Match GhcPs (LocatedA (body GhcPs))))
          => ExactPrint (MatchGroup GhcPs (LocatedA (body GhcPs))) where
  getAnnotationEntry (MG _ (L l _)) = fromAnn l
  setAnnotationAnchor (MG (origin,an) (L l matches)) anc ts cs
    = MG (origin,an) (L (setAnchorEpa l anc ts cs) matches)

  exact (MG (origin,an) (L l matches)) = do
    (an0,matches') <- markAnnListA an $ markAnnotated matches
    return (MG (origin, an0) (L l matches'))

-- ---------------------------------------------------------------------

instance (ExactPrint body) => ExactPrint (HsRecFields GhcPs body) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (HsRecFields (oc,cc) fields mdot) = do
    oc' <- markEpToken oc
    fields' <- mapM markAnnotated fields
    mdot' <- case mdot of
      Nothing -> return Nothing
      Just (L ss d) -> do
        ss' <- printStringAtA ss ".."
        return $ Just (L ss' d)
      -- Note: mdot contains the SrcSpan where the ".." appears, if present
    cc' <- markEpToken cc
    return (HsRecFields (oc',cc') fields' mdot')

-- ---------------------------------------------------------------------

instance (ExactPrint body)
    => ExactPrint (HsFieldBind (LocatedA (FieldOcc GhcPs)) body) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsFieldBind an f arg isPun) = do
    debugM $ "HsFieldBind"
    f' <- markAnnotated f
    (an0, arg') <- if isPun then return (an, arg)
             else do
               an0 <- mapM markEpToken an
               arg' <- markAnnotated arg
               return (an0, arg')
    return (HsFieldBind an0 f' arg' isPun)

-- ---------------------------------------------------------------------

instance (ExactPrint body)
    => ExactPrint (HsFieldBind (LocatedAn NoEpAnns (FieldLabelStrings GhcPs)) body) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsFieldBind an f arg isPun) = do
    debugM $ "HsFieldBind FieldLabelStrings"
    f' <- markAnnotated f
    (an0, arg') <- if isPun then return (an, arg)
             else do
               an0 <- mapM markEpToken an
               arg' <- markAnnotated arg
               return (an0, arg')
    return (HsFieldBind an0 f' arg' isPun)

-- ---------------------------------------------------------------------

instance ExactPrint (LHsRecUpdFields GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact flds@(RegularRecUpdFields    { recUpdFields  = rbinds }) = do
    debugM $ "RegularRecUpdFields"
    rbinds' <- mapM markAnnotated rbinds
    return $ flds { recUpdFields = rbinds' }
  exact flds@(OverloadedRecUpdFields { olRecUpdFields = pbinds }) = do
    debugM $ "OverloadedRecUpdFields"
    pbinds' <- mapM markAnnotated pbinds
    return $ flds { olRecUpdFields = pbinds' }

-- ---------------------------------------------------------------------

instance ExactPrint (FieldLabelStrings GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (FieldLabelStrings fs) = FieldLabelStrings <$> markAnnotated fs

-- ---------------------------------------------------------------------

instance ExactPrint (DotFieldOcc GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (DotFieldOcc an (L loc (FieldLabelString fs))) = do
    an0 <- markLensFun an lafDot (\ml -> mapM markEpToken ml)
    -- The field name has a SrcSpanAnnN, print it as a
    -- LocatedN RdrName
    L loc' _ <- markAnnotated (L loc (mkVarUnqual (mkFastStringShortText fs)))
    return (DotFieldOcc an0 (L loc' (FieldLabelString fs)))

-- ---------------------------------------------------------------------

instance ExactPrint (HsTupArg GhcPs) where
  getAnnotationEntry (Present _ _) = NoEntryVal
  getAnnotationEntry (Missing (EpAnn _ False _)) = NoEntryVal
  getAnnotationEntry (Missing an)   = fromAnn an

  setAnnotationAnchor (Present a b) _ _ _ = Present a b
  setAnnotationAnchor (Missing an)   anc ts cs = Missing (setAnchorEpa an anc ts cs)

  exact (Present a e) = Present a <$> markAnnotated e

  exact a@(Missing (EpAnn _ False _)) = return a
  exact a@(Missing _) = printStringAdvance "," >> return a

-- ---------------------------------------------------------------------

instance ExactPrint (HsCmdTop GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (HsCmdTop a cmd) = HsCmdTop a <$> markAnnotated cmd

-- ---------------------------------------------------------------------

instance ExactPrint (HsCmd GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsCmdArrApp (isU, l) arr arg HsFirstOrderApp True) = do
    arr' <- markAnnotated arr
    l' <- case isU of
      UnicodeSyntax -> printStringAtAA l  "⤙"
      NormalSyntax -> printStringAtAA l  "-<"
    arg' <- markAnnotated arg
    return (HsCmdArrApp (isU, l') arr' arg' HsFirstOrderApp True)
  exact (HsCmdArrApp (isU, l) arr arg HsFirstOrderApp False) = do
    arg' <- markAnnotated arg
    l' <- case isU of
      UnicodeSyntax -> printStringAtAA l  "⤚"
      NormalSyntax -> printStringAtAA l  ">-"
    arr' <- markAnnotated arr
    return (HsCmdArrApp (isU, l') arr' arg' HsFirstOrderApp False)
  exact (HsCmdArrApp (isU, l) arr arg HsHigherOrderApp True) = do
    arr' <- markAnnotated arr
    l' <- case isU of
      UnicodeSyntax -> printStringAtAA l  "⤛"
      NormalSyntax -> printStringAtAA l  "-<<"
    arg' <- markAnnotated arg
    return (HsCmdArrApp (isU, l') arr' arg' HsHigherOrderApp True)
  exact (HsCmdArrApp (isU, l) arr arg HsHigherOrderApp False) = do
    arg' <- markAnnotated arg
    l' <- case isU of
      UnicodeSyntax -> printStringAtAA l  "⤜"
      NormalSyntax -> printStringAtAA l  ">>-"
    arr' <- markAnnotated arr
    return (HsCmdArrApp (isU, l') arr' arg' HsHigherOrderApp False)

  exact (HsCmdArrForm (o,c) e fixity cs) = do
    o' <- markEpUniToken o
    (e',cs') <- case (fixity, cs) of
      (Infix, (arg1:argrest)) -> do
        arg1' <- markAnnotated arg1
        e' <- markAnnotated e
        argrest' <- mapM markAnnotated argrest
        return (e', arg1':argrest')
      (Prefix, _) -> do
        e' <- markAnnotated e
        cs' <- mapM markAnnotated cs
        return (e', cs')
      (Infix, []) -> error "Not possible"
    c' <- markEpUniToken c
    return (HsCmdArrForm (o',c') e' fixity cs')

  exact (HsCmdApp an e1 e2) = do
    e1' <- markAnnotated e1
    e2' <- markAnnotated e2
    return (HsCmdApp an e1' e2')

  exact (HsCmdLam an lam_variant matches) = do
    an0 <- markLensFun an lepl_lambda markEpToken
    an1 <- case lam_variant of
             LamSingle -> return an0
             LamCase -> markLensFun an0 lepl_case (\ml -> mapM (\l -> printStringAtAA l "case") ml)
             LamCases -> markLensFun an0 lepl_case (\ml -> mapM (\l -> printStringAtAA l "cases") ml)
    matches' <- markAnnotated matches
    return (HsCmdLam an1 lam_variant matches')

  exact (HsCmdPar (lpar, rpar) e) = do
    lpar' <- markEpToken lpar
    e' <- markAnnotated e
    rpar' <- markEpToken rpar
    return (HsCmdPar (lpar', rpar') e')

  exact (HsCmdCase an e alts) = do
    an0 <- markLensFun an lhsCaseAnnCase markEpToken
    e' <- markAnnotated e
    an1 <- markLensFun an0 lhsCaseAnnOf markEpToken
    alts' <- markAnnotated alts
    return (HsCmdCase an1 e' alts')

  exact (HsCmdIf an a e1 e2 e3) = do
    an0 <- markLensFun an laiIf markEpToken
    e1' <- markAnnotated e1
    an1 <- markLensFun an0 laiThenSemi (\mt -> mapM markEpToken mt)
    an2 <- markLensFun an1 laiThen markEpToken
    e2' <- markAnnotated e2
    an3 <- markLensFun an2 laiElseSemi (\mt -> mapM markEpToken mt)
    an4 <- markLensFun an3 laiElse markEpToken
    e3' <- markAnnotated e3
    return (HsCmdIf an4 a e1' e2' e3')

  exact (HsCmdLet (tkLet, tkIn) binds e) = do
    setLayoutBoth $ do -- Make sure the 'in' gets indented too
      tkLet' <- markEpToken tkLet
      binds' <- markAnnotated binds
      tkIn' <- markEpToken tkIn
      e' <- markAnnotated e
      return (HsCmdLet (tkLet', tkIn') binds' e')

  exact (HsCmdDo (an0,loc) es) = do
    debugM $ "HsCmdDo"
    loc' <- printStringAtAA loc "do"
    (an1,es') <- markAnnListD an0 $ do markAnnotated es
    return (HsCmdDo (an1,loc') es')

-- ---------------------------------------------------------------------

instance (
  ExactPrint (LocatedA (body GhcPs)),
                 Anno (StmtLR GhcPs GhcPs (LocatedA (body GhcPs))) ~ SrcSpanAnnA,
           Anno [GenLocated SrcSpanAnnA (StmtLR GhcPs GhcPs (LocatedA (body GhcPs)))] ~ SrcSpanAnnA,
           (ExactPrint (LocatedA [LocatedA (StmtLR GhcPs GhcPs (LocatedA (body GhcPs)))])))
   => ExactPrint (StmtLR GhcPs GhcPs (LocatedA (body GhcPs))) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _s = a

  exact (LastStmt a body b c) = do
    debugM $ "LastStmt"
    body' <- markAnnotated body
    return (LastStmt a body' b c)

  exact (BindStmt an pat body) = do
    debugM $ "BindStmt"
    pat' <- markAnnotated pat
    an0 <- markEpUniToken an
    body' <- markAnnotated body
    return (BindStmt an0 pat' body')

  exact (BodyStmt a body b c) = do
    debugM $ "BodyStmt"
    body' <- markAnnotated body
    return (BodyStmt a body' b c)

  exact (LetStmt tlet binds) = do
    debugM $ "LetStmt"
    tlet' <- markEpToken tlet
    binds' <- markAnnotated binds
    return (LetStmt tlet' binds')

  exact (ParStmt a pbs b c) = do
    debugM $ "ParStmt"
    pbs' <- markAnnotated pbs
    return (ParStmt a pbs' b c)

  exact (TransStmt an form stmts b using by c d e) = do
    debugM $ "TransStmt"
    stmts' <- mapM markAnnotated stmts
    (an', by', using') <- exactTransStmt an by using form
    return (TransStmt an' form stmts' b using' by' c d e)

  exact (RecStmt (an,r) (L ls stmts) a b c d e) = do
    debugM $ "RecStmt"
    r' <- markEpToken r
    L ls' (List an1 stmts') <- markAnnotated (L ls (List an stmts))
    return (RecStmt (an1,r') (L ls' stmts') a b c d e)

-- ---------------------------------------------------------------------

instance ExactPrint (ParStmtBlock GhcPs GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (ParStmtBlock a stmts b c) = do
    stmts' <- mapM markAnnotated stmts
    return (ParStmtBlock a stmts' b c)

exactTransStmt :: (Monad m, Monoid w)
  => AnnTransStmt -> Maybe (LHsExpr GhcPs) -> (LHsExpr GhcPs) -> TransForm
  -> EP w m (AnnTransStmt, Maybe (LHsExpr GhcPs), (LHsExpr GhcPs))
exactTransStmt (AnnTransStmt at ag ab au) by using ThenForm = do
  debugM $ "exactTransStmt:ThenForm"
  at' <- markEpToken at
  using' <- markAnnotated using
  case by of
    Nothing -> return (AnnTransStmt at' ag ab au, by, using')
    Just b -> do
      ab' <- mapM markEpToken ab
      b' <- markAnnotated b
      return ((AnnTransStmt at' ag ab' au), Just b', using')
exactTransStmt (AnnTransStmt at ag ab au) by using GroupForm = do
  debugM $ "exactTransStmt:GroupForm"
  at' <- markEpToken at
  ag' <- mapM markEpToken ag
  (ab', by') <- case by of
    Nothing -> return (ab, by)
    Just b -> do
      ab0 <- mapM markEpToken ab
      b' <- markAnnotated b
      return (ab0, Just b')
  au' <- mapM markEpToken au
  using' <- markAnnotated using
  return (AnnTransStmt at' ag' ab' au', by', using')

-- ---------------------------------------------------------------------

instance ExactPrint (TyClDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _s = a

  exact (FamDecl a decl) = do
    decl' <- markAnnotated decl
    return (FamDecl a decl')

  exact (SynDecl { tcdSExt = AnnSynDecl ops cps t eq
                 , tcdLName = ltycon, tcdTyVars = tyvars, tcdFixity = fixity
                 , tcdRhs = rhs }) = do
    -- There may be arbitrary parens around parts of the constructor
    -- that are infix.  Turn these into comments so that they feed
    -- into the right place automatically
    -- TODO: no longer sorting on insert. What now?
    epTokensToComments "(" ops
    epTokensToComments ")" cps
    t' <- markEpToken t

    (_,ltycon', tyvars',_,_) <- exactVanillaDeclHead ltycon tyvars fixity Nothing
    eq' <- markEpToken eq
    rhs' <- markAnnotated rhs
    return (SynDecl { tcdSExt = AnnSynDecl [] [] t' eq'
                    , tcdLName = ltycon', tcdTyVars = tyvars', tcdFixity = fixity
                    , tcdRhs = rhs' })

  exact (DataDecl { tcdDExt = x, tcdLName = ltycon, tcdTyVars = tyvars
                  , tcdFixity = fixity, tcdDataDefn = defn, tcdModifiers = mods }) = do
    mods' <- mapM markAnnotated mods
    (_,ltycon', tyvars', _, defn') <-
      exactDataDefn (exactVanillaDeclHead ltycon tyvars fixity) defn
    return (DataDecl { tcdDExt = x, tcdLName = ltycon', tcdTyVars = tyvars'
                     , tcdFixity = fixity, tcdDataDefn = defn', tcdModifiers = mods' })

  -- -----------------------------------

  exact (ClassDecl {tcdCExt = (AnnClassDecl c ops cps vb w al, lo),
                    tcdCtxt = context, tcdLName = lclas, tcdTyVars = tyvars,
                    tcdFixity = fixity,
                    tcdFDs  = fds,
                    tcdDecls = L ld decls,
                    tcdModifiers = mods})
      -- TODO: add a test that demonstrates tcdDocs
      -- TODO:AZ do we need the distinction between null decls and not?
      | null decls -- No "where" part
      = do
          (mods', c', w', vb', fds', lclas', tyvars',context') <- top_matter
          (al',_) <- markAnnListA al $ return ()
          return (ClassDecl {tcdCExt = (AnnClassDecl c' [] [] vb' w' al', lo),
                             tcdCtxt = context', tcdLName = lclas', tcdTyVars = tyvars',
                             tcdFixity = fixity,
                             tcdFDs  = fds',
                             tcdDecls = L ld decls,
                             tcdModifiers = mods'})

      | otherwise       -- Laid out
      = do
          (mods', c', w', vb', fds', lclas', tyvars',context') <- top_matter
          (L ld' (List al' decls')) <- markAnnotated (L ld (List al (filter notDocDecl decls)))
          return (ClassDecl {tcdCExt = (AnnClassDecl c' [] [] vb' w' al', lo),
                             tcdCtxt = context', tcdLName = lclas', tcdTyVars = tyvars',
                             tcdFixity = fixity,
                             tcdFDs  = fds',
                             tcdDecls = L ld' decls',
                             tcdModifiers = mods'})
      where
        top_matter = do
          mods' <- mapM markAnnotated mods
          epTokensToComments "(" ops
          epTokensToComments ")" cps
          c' <- markEpToken c
          (_,lclas', tyvars',_,context') <- exactVanillaDeclHead lclas tyvars fixity context
          (vb', fds') <- if (null fds)
            then return (vb, fds)
            else do
              vb' <- markEpToken vb
              fds' <- mapM markAnnotated fds
              return (vb', fds')
          w' <- markEpToken w
          return (mods', c', w', vb', fds', lclas', tyvars',context')


-- ---------------------------------------------------------------------

instance ExactPrint (FunDep GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (FunDep an ls rs') = do
    ls' <- mapM markAnnotated ls
    an0 <- markEpUniToken an
    rs'' <- mapM markAnnotated rs'
    return (FunDep an0 ls' rs'')

-- ---------------------------------------------------------------------

instance ExactPrint (FamilyDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (FamilyDecl { fdExt = AnnFamilyDecl ops cps t d f dc eq vb w dd
                    , fdInfo = info
                    , fdTopLevel = top_level
                    , fdLName = ltycon
                    , fdTyVars = tyvars
                    , fdFixity = fixity
                    , fdResultSig = L lr result
                    , fdInjectivityAnn = mb_inj }) = do
    (d',t') <- exactFlavour (d,t) info
    f' <- exact_top_level f

    epTokensToComments "(" ops
    epTokensToComments ")" cps
    (_,ltycon', tyvars',_,_) <- exactVanillaDeclHead ltycon tyvars fixity Nothing
    (dc', eq', result') <- exact_kind (dc, eq)
    (vb', mb_inj') <-
      case mb_inj of
        Nothing -> return (vb, mb_inj)
        Just inj -> do
          vb' <- markEpToken vb
          inj' <- markAnnotated inj
          return (vb', Just inj')
    (w', dd', info') <-
             case info of
               ClosedTypeFamily an mb_eqns -> do
                 w' <- markEpToken w
                 (an', dd', mb_eqns') <-
                   case mb_eqns of
                     Nothing -> do
                       dd' <- markEpToken dd
                       return (an, dd', mb_eqns)
                     Just (L le eqns) -> do
                       (L le' (List an' eqns')) <- markAnnotated (L le (List an eqns))
                       return (an', dd, Just (L le' eqns'))
                 return (w', dd', ClosedTypeFamily an' mb_eqns')
               _ -> return (w, dd, info)
    return (FamilyDecl { fdExt = AnnFamilyDecl [] [] t' d' f' dc' eq' vb' w' dd'
                       , fdInfo = info'
                       , fdTopLevel = top_level
                       , fdLName = ltycon'
                       , fdTyVars = tyvars'
                       , fdFixity = fixity
                       , fdResultSig = L lr result'
                       , fdInjectivityAnn = mb_inj' })
    where
      exact_top_level tfamily =
        case top_level of
          TopLevel    -> markEpToken tfamily
          NotTopLevel -> do
            -- It seems that in some kind of legacy
            -- mode the 'family' keyword is still
            -- accepted.
            markEpToken tfamily

      exact_kind (tdcolon, tequal) =
        case result of
          NoSig    _         -> return (tdcolon, tequal, result)
          KindSig  x kind    -> do
            tdcolon' <- markEpUniToken tdcolon
            kind' <- markAnnotated kind
            return (tdcolon', tequal, KindSig  x kind')
          TyVarSig x tv_bndr -> do
            tequal' <- markEpToken tequal
            tv_bndr' <- markAnnotated tv_bndr
            return (tdcolon, tequal', TyVarSig x tv_bndr')


exactFlavour :: (Monad m, Monoid w) => (EpToken "data", EpToken "type") -> FamilyInfo GhcPs -> EP w m (EpToken "data", EpToken "type")
exactFlavour (td,tt) DataFamily {}         = (\td' -> (td',tt)) <$> markEpToken td
exactFlavour (td,tt) OpenTypeFamily {}     = (td,)              <$> markEpToken tt
exactFlavour (td,tt) (ClosedTypeFamily {}) = (td,)              <$> markEpToken tt

-- ---------------------------------------------------------------------

exactDataDefn
  :: (Monad m, Monoid w)
  => (Maybe (LHsContext GhcPs) -> EP w m (r
                                         , LocatedN RdrName
                                         , a
                                         , b
                                         , Maybe (LHsContext GhcPs))) -- Printing the header
  -> HsDataDefn GhcPs
  -> EP w m ( r -- ^ from exactHdr
            , LocatedN RdrName, a, b, HsDataDefn GhcPs)
exactDataDefn exactHdr
                 (HsDataDefn { dd_ext = AnnDataDefn ops cps t nt d i dc w al eq
                             , dd_ctxt = context
                             , dd_cType = mb_ct
                             , dd_kindSig = mb_sig
                             , dd_cons = L ld condecls, dd_derivs = derivings }) = do


  epTokensToComments "(" ops
  epTokensToComments ")" cps

  (t',nt',d') <- case condecls of
    DataTypeCons is_type_data _ -> do
      t' <- if is_type_data
                then markEpToken t
                else return t
      d' <- markEpToken d
      return (t',nt,d')
    NewTypeCon   _ -> do
      nt' <- markEpToken nt
      return (t, nt', d)

  i' <- markEpToken i -- optional 'instance'
  mb_ct' <- mapM markAnnotated mb_ct
  (anx, ln', tvs', b, mctxt') <- exactHdr context
  (dc', mb_sig') <- case mb_sig of
    Nothing -> return (dc, Nothing)
    Just kind -> do
      dc' <- markEpUniToken dc
      kind' <- markAnnotated kind
      return (dc', Just kind')
  w' <- if (needsWhere condecls)
    then markEpToken w
    else return w
  (eq', al', condecls') <- exact_condecls eq al (L ld condecls)
  derivings' <- mapM markAnnotated derivings
  return (anx, ln', tvs', b,
                 (HsDataDefn { dd_ext = AnnDataDefn [] [] t' nt' d' i' dc' w' al' eq'
                             , dd_ctxt = mctxt'
                             , dd_cType = mb_ct'
                             , dd_kindSig = mb_sig'
                             , dd_cons = condecls', dd_derivs = derivings' }))


exactVanillaDeclHead :: (Monad m, Monoid w)
                     => LocatedN RdrName
                     -> LHsQTyVars GhcPs
                     -> LexicalFixity
                     -> Maybe (LHsContext GhcPs)
                     -> EP w m ( () -- TO allow use in exactDataDefn
                               , LocatedN RdrName
                               , LHsQTyVars GhcPs
                               , (), Maybe (LHsContext GhcPs))
exactVanillaDeclHead thing tvs@(HsQTvs { hsq_explicit = tyvars }) fixity context = do
  let
    exact_tyvars (varl:varsr)
      | hvarsr : tvarsr@(_ : _) <- varsr
      , fixity == Infix = do
          varl' <- markAnnotated varl
          thing' <- markAnnotated thing
          hvarsr' <- markAnnotated hvarsr
          tvarsr' <- mapM markAnnotated tvarsr
          return (thing', varl':hvarsr':tvarsr')
      | fixity == Infix = do
          varl' <- markAnnotated varl
          thing' <- markAnnotated thing
          varsr' <- mapM markAnnotated varsr
          return (thing', varl':varsr')
      | otherwise = do
          thing' <- markAnnotated thing
          vs <- mapM markAnnotated (varl:varsr)
          return (thing', vs)
    exact_tyvars [] = do
      thing' <- markAnnotated thing
      return (thing', [])
  context' <- markAnnotated context
  (thing', tyvars') <- exact_tyvars tyvars
  return ((), thing', tvs { hsq_explicit = tyvars' }, (), context')

-- ---------------------------------------------------------------------

instance ExactPrint (InjectivityAnn GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (InjectivityAnn rarrow lhs rhs) = do
    lhs' <- markAnnotated lhs
    rarrow' <- markEpUniToken rarrow
    rhs' <- mapM markAnnotated rhs
    return (InjectivityAnn rarrow' lhs' rhs')

-- ---------------------------------------------------------------------

class Typeable flag => ExactPrintTVFlag flag where
  exactTVDelimiters :: (Monad m, Monoid w)
    => AnnTyVarBndr -> flag
    -> EP w m (HsTyVarBndr flag GhcPs)
    -> EP w m (AnnTyVarBndr, flag, HsTyVarBndr flag GhcPs)

instance ExactPrintTVFlag () where
  exactTVDelimiters (AnnTyVarBndr os cs ap dc) flag thing_inside = do
    os' <- markEpaLocationAll os "("
    r <- thing_inside
    cs' <- markEpaLocationAll cs ")"
    return (AnnTyVarBndr os' cs' ap dc, flag, r)

instance ExactPrintTVFlag Specificity where
  exactTVDelimiters (AnnTyVarBndr os cs ap dc) s thing_inside = do
    os' <- markEpaLocationAll os open
    r <- thing_inside
    cs' <- markEpaLocationAll cs close
    return (AnnTyVarBndr os' cs' ap dc, s, r)
    where
      (open, close) = case s of
        SpecifiedSpec -> ("(", ")")
        InferredSpec  -> ("{", "}")

instance ExactPrintTVFlag (HsBndrVis GhcPs) where
  exactTVDelimiters (AnnTyVarBndr os cs ap dc) bvis thing_inside = do
    bvis' <- case bvis of
      HsBndrRequired _ -> return bvis
      HsBndrInvisible at -> HsBndrInvisible <$> markEpToken at
    os' <- markEpaLocationAll os "("
    r <- thing_inside
    cs' <- markEpaLocationAll cs ")"
    return (AnnTyVarBndr os' cs' ap dc, bvis', r)

instance ExactPrintTVFlag flag => ExactPrint (HsTyVarBndr flag GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsTvb an flag n (HsBndrNoKind _)) = do
    r <- exactTVDelimiters an flag $  do
           n' <- markAnnotated n
           return (HsTvb an flag n' (HsBndrNoKind noExtField))
    case r of
      (an', flag', HsTvb _ _ n'' k'') -> return (HsTvb an' flag' n'' k'')

  exact (HsTvb an@(AnnTyVarBndr os cs ap dc) flag n (HsBndrKind _ k)) = do
    r <- exactTVDelimiters an flag $ do
          n' <- markAnnotated n
          dc' <- markEpUniToken dc
          k' <- markAnnotated k
          let an0 = AnnTyVarBndr os cs ap dc'
          return (HsTvb an0 flag n' (HsBndrKind noExtField k'))
    case r of
      (an',flag', HsTvb an1 _ n'' k'') -> return (HsTvb (an'{ atv_dcolon = atv_dcolon an1 }) flag' n'' k'')

instance ExactPrint (HsBndrVar GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsBndrVar x n) = do
    n' <- markAnnotated n
    return (HsBndrVar x n')
  exact (HsBndrWildCard h) = do
    h' <- exactHole h
    return (HsBndrWildCard h')

-- ---------------------------------------------------------------------

instance ExactPrint (HsType GhcPs) where
  getAnnotationEntry _         = NoEntryVal
  setAnnotationAnchor a _ _ _s = a

  exact (HsForAllTy { hst_xforall = an
                    , hst_tele = tele, hst_body = ty }) = do
    tele' <- markAnnotated tele
    ty' <- markAnnotated ty
    return (HsForAllTy { hst_xforall = an
                       , hst_tele = tele', hst_body = ty' })

  exact (HsQualTy x ctxt ty) = do
    ctxt' <- markAnnotated ctxt
    ty' <- markAnnotated ty
    return (HsQualTy x ctxt' ty')
  exact (HsTyVar an promoted name) = do
    an0 <- if (promoted == IsPromoted)
             then markEpToken an
             else return an
    name' <- markAnnotated name
    return (HsTyVar an0 promoted name')
  exact (HsAppTy an t1 t2) = do
    t1' <- markAnnotated t1
    t2' <- markAnnotated t2
    return (HsAppTy an t1' t2')
  exact (HsAppKindTy at ty ki) = do
    ty' <- markAnnotated ty
    at' <- markEpToken at
    ki' <- markAnnotated ki
    return (HsAppKindTy at' ty' ki')
  exact (HsFunTy an mult ty1 ty2) = do
    (mult', ty1') <- markModifiedFunArrOf mult (markAnnotated ty1)
    ty2' <- markAnnotated ty2
    return (HsFunTy an mult' ty1' ty2')
  exact (HsListTy (o,c) t) = do
    o' <- markEpToken o
    t' <- markAnnotated t
    c' <- markEpToken c
    return (HsListTy (o',c') t')
  exact (HsTupleTy an con tys) = do
    an0 <- markOpeningParen an
    tys' <- mapM markAnnotated tys
    an1 <- markClosingParen an0
    return (HsTupleTy an1 con tys')
  exact (HsSumTy an tys) = do
    an0 <- markOpeningParen an
    tys' <- mapM markAnnotated tys
    an1 <- markClosingParen an0
    return (HsSumTy an1 tys')
  exact (HsOpTy x t1 lo t2) = do
    t1' <- markAnnotated t1
    lo' <- markAnnotated lo
    t2' <- markAnnotated t2
    return (HsOpTy x t1' lo' t2')
  exact (HsParTy (o,c) ty) = do
    o' <- markEpToken o
    ty' <- markAnnotated ty
    c' <- markEpToken c
    return (HsParTy (o',c') ty')
  exact (HsIParamTy an n t) = do
    n' <- markAnnotated n
    an0 <- markEpUniToken an
    t' <- markAnnotated t
    return (HsIParamTy an0 n' t')
  exact (HsStarTy tokstar) = do
    tokstar' <- markEpUniToken tokstar
    return (HsStarTy tokstar')
  exact (HsKindSig an ty k) = do
    ty' <- markAnnotated ty
    an0 <- markEpUniToken an
    k' <- markAnnotated k
    return (HsKindSig an0 ty' k')
  exact (HsSpliceTy a splice) = do
    splice' <- markAnnotated splice
    return (HsSpliceTy a splice')
  exact (HsDocTy an ty doc) = do
    ty' <- markAnnotated ty
    return (HsDocTy an ty' doc)
  exact (XHsType (HsBangTy ann (HsSrcBang mt up str) ty)) = do
    (ann', mt') <- exactBang (ann, mt) str
    ty' <- markAnnotated ty
    return (XHsType (HsBangTy ann' (HsSrcBang mt' up str) ty'))
  -- mkGadtDecl sometimes leaves HsRecTy intact instead of converting
  -- it to RecConGADT, counting on the renamer to reject it later on.
  -- Exact printing must cope with it.
  exact (XHsType (HsRecTy (o,c) flds)) = do
    o' <- markEpToken o
    flds' <- markAnnotated flds
    c' <- markEpToken c
    return (XHsType (HsRecTy (o',c') flds'))
  exact (HsExplicitListTy (sq,o,c) prom tys) = do
    sq' <- if (isPromoted prom)
             then markEpToken sq
             else return sq
    o' <- markEpToken o
    tys' <- mapM markAnnotated tys
    c' <- markEpToken c
    return (HsExplicitListTy (sq',o',c') prom tys')
  exact (HsExplicitTupleTy (sq, an) prom tys) = do
    sq' <- if (isPromoted prom)
              then markEpToken sq
              else return sq
    an0 <- markOpeningParen an
    tys' <- mapM markAnnotated tys
    an1 <- markClosingParen an0
    return (HsExplicitTupleTy (sq', an1) prom tys')
  exact (HsTyLit an lit) = do
    lit' <- withPpr lit
    return (HsTyLit an lit')
  exact (HsWildCardTy h) = do
    h' <- exactHole h
    return (HsWildCardTy h')
  exact x = error $ "missing match for HsType:" ++ showAst x

-- ---------------------------------------------------------------------

instance ExactPrint (HsForAllTelescope GhcPs) where
  getAnnotationEntry (HsForAllVis an _)   = fromAnn an
  getAnnotationEntry (HsForAllInvis an _) = fromAnn an

  setAnnotationAnchor (HsForAllVis an a) anc ts cs = HsForAllVis (setAnchorEpa an anc ts cs) a
  setAnnotationAnchor (HsForAllInvis an a) anc ts cs = HsForAllInvis (setAnchorEpa an anc ts cs) a

  exact (HsForAllVis (EpAnn l (f,r) cs) bndrs)   = do
    f' <- markEpUniToken f
    bndrs' <- mapM markAnnotated bndrs
    r' <- markEpUniToken r
    return (HsForAllVis (EpAnn l (f',r') cs) bndrs')

  exact (HsForAllInvis (EpAnn l (f,d) cs) bndrs) = do
    f' <- markEpUniToken f
    bndrs' <- mapM markAnnotated bndrs
    d' <- markEpToken d
    return (HsForAllInvis (EpAnn l (f',d') cs) bndrs')

-- ---------------------------------------------------------------------

instance ExactPrint (HsDerivingClause GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsDerivingClause { deriv_clause_ext      = an
                          , deriv_clause_strategy = dcs
                          , deriv_clause_tys      = dct }) = do
    an0 <- markEpToken an
    dcs0 <- case dcs of
            Just (L _ ViaStrategy{}) -> return dcs
            _ -> mapM markAnnotated dcs
    dct' <- markAnnotated dct
    dcs1 <- case dcs0 of
            Just (L _ ViaStrategy{}) -> mapM markAnnotated dcs0
            _ -> return dcs0
    return (HsDerivingClause { deriv_clause_ext      = an0
                             , deriv_clause_strategy = dcs1
                             , deriv_clause_tys      = dct' })

-- ---------------------------------------------------------------------

instance ExactPrint (DerivStrategy GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (StockStrategy an)    = do
    an0 <- markEpToken an
    return (StockStrategy an0)
  exact (AnyclassStrategy an) = do
    an0 <- markEpToken an
    return (AnyclassStrategy an0)
  exact (NewtypeStrategy an)  = do
    an0 <- markEpToken an
    return (NewtypeStrategy an0)
  exact (ViaStrategy (XViaStrategyPs an ty)) = do
    an0 <- markEpToken an
    ty' <- markAnnotated ty
    return (ViaStrategy (XViaStrategyPs an0 ty'))

-- ---------------------------------------------------------------------

instance (ExactPrint a) => ExactPrint (HsContextDetails GhcPs a) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsContext (opens, closes) tys) = do
    opens' <- mapM markEpToken opens
    tys' <- mapM markAnnotated tys
    closes' <- mapM markEpToken closes
    return (HsContext (opens', closes') tys')


-- ---------------------------------------------------------------------

instance ExactPrint (DerivClauseTys GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (DctSingle x ty) = do
    ty' <- markAnnotated ty
    return (DctSingle x ty')
  exact (DctMulti (op,cp) tys) = do
    op' <- markEpToken op
    tys' <- mapM markAnnotated tys
    cp' <- markEpToken cp
    return (DctMulti (op',cp') tys')

-- ---------------------------------------------------------------------

instance ExactPrint (HsSigType GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsSig a bndrs ty) = do
    bndrs' <- markAnnotated bndrs
    ty' <- markAnnotated ty
    return (HsSig a bndrs' ty')

-- ---------------------------------------------------------------------

instance ExactPrint (LocatedN RdrName) where
  getAnnotationEntry (L sann _) = fromAnn sann
  setAnnotationAnchor = setAnchorAn

  exact (L (EpAnn anc ann cs) n) = do
    ann' <-
      case ann of
        NameAnn a l t -> do
          mn <- markName a (Just (l,n))
          case mn of
            (a', (Just (l',_n))) -> do
              return (NameAnn a' l' t)
            _ -> error "ExactPrint (LocatedN RdrName)"
        NameAnnCommas a commas t -> do
          a0 <- markNameAdornmentO a
          commas' <- forM commas markEpToken
          a1 <- markNameAdornmentC a0
          return (NameAnnCommas a1 commas' t)
        NameAnnBars (o,c) bars t -> do
          o' <- markEpToken o
          bars' <- mapM markEpToken bars
          c' <- markEpToken c
          return (NameAnnBars (o',c') bars' t)
        NameAnnOnly a t -> do
          (a',_) <- markName a Nothing
          return (NameAnnOnly a' t)
        NameAnnRArrow o nl c t -> do
          o' <- mapM markEpToken o
          nl' <- markEpUniToken nl
          c' <- mapM markEpToken c
          return (NameAnnRArrow o' nl' c' t)
        NameAnnQuote q name t -> do
          debugM $ "NameAnnQuote"
          q' <- markEpToken q
          (L name' _) <- markAnnotated (L name n)
          return (NameAnnQuote q' name' t)
        NameAnnTrailing t -> do
          _anc' <- printUnicode anc n
          return (NameAnnTrailing t)
    return (L (EpAnn anc ann' cs) n)


markNameAdornmentO :: (Monad m, Monoid w) => NameAdornment -> EP w m NameAdornment
markNameAdornmentO (NameParens o c) = do
  o' <- markEpToken o
  return (NameParens o' c)
markNameAdornmentO (NameParensHash o c) = do
  o' <- markEpToken o
  return (NameParensHash o' c)
markNameAdornmentO (NameBackquotes o c) = do
  o' <- markEpToken o
  return (NameBackquotes o' c)
markNameAdornmentO (NameSquare o c) = do
  o' <- markEpToken o
  return (NameSquare o' c)
markNameAdornmentO NameNoAdornment      = return NameNoAdornment

markNameAdornmentC :: (Monad m, Monoid w) => NameAdornment -> EP w m NameAdornment
markNameAdornmentC (NameParens o c) = do
  c' <- markEpToken c
  return (NameParens o c')
markNameAdornmentC (NameParensHash o c) = do
  c' <- markEpToken c
  return (NameParensHash o c')
markNameAdornmentC (NameBackquotes o c) = do
  c' <- markEpToken c
  return (NameBackquotes o c')
markNameAdornmentC (NameSquare o c) = do
  c' <- markEpToken c
  return (NameSquare o c')
markNameAdornmentC NameNoAdornment      = return NameNoAdornment

printUnicode :: (Monad m, Monoid w) => EpaLocation -> RdrName -> EP w m EpaLocation
printUnicode anc n = do
  let str = case (showPprUnsafe n) of
            -- TODO: unicode support?
              "forall" -> if spanLength (epaLocationRealSrcSpan anc) == 1 then "∀" else "forall"
              s -> s
  loc <- printStringAtAAC NoCaptureComments (EpaDelta (getHasLoc anc) (SameLine 0) []) str
  case loc of
    EpaSpan _ -> return anc
    EpaDelta ss dp [] -> return $ EpaDelta ss dp []
    EpaDelta _ _ _cs  -> error "printUnicode should not capture comments"


markName :: (Monad m, Monoid w)
  => NameAdornment -> Maybe (EpaLocation,RdrName)
  -> EP w m (NameAdornment, Maybe (EpaLocation,RdrName))
markName adorn mname = do
  adorn0 <- markNameAdornmentO adorn
  mname' <-
    case mname of
      Nothing -> return Nothing
      Just (name, a) -> do
        name' <- printStringAtAAC CaptureComments name (showPprUnsafe a)
        return (Just (name',a))
  adorn1 <- markNameAdornmentC adorn0
  return (adorn1, mname')

markTrailing :: (Monad m, Monoid w) => [TrailingAnn] -> EP w m [TrailingAnn]
markTrailing ts = do
  p <- getPosP
  debugM $ "markTrailing:" ++ showPprUnsafe (p,ts)
  mapM markKwT ts

-- ---------------------------------------------------------------------

-- based on pp_condecls in Decls.hs
exact_condecls :: (Monad m, Monoid w)
  => EpToken "=" -> AnnList
  -> LocatedA (DataDefnCons (LConDecl GhcPs))
  -> EP w m (EpToken "=", AnnList, LocatedA (DataDefnCons (LConDecl GhcPs)))
exact_condecls eq al (L ld decls)
  | gadt_syntax                  -- In GADT syntax
  = do
      (L ld' (List al' cs')) <- markAnnotated (L ld (List al cs))
      return (eq, al', L ld' (conds cs'))
  | otherwise                    -- In H98 syntax
  = do
      eq0 <- markEpToken eq
      -- cs' <- mapM markAnnotated cs
      L ld' cs' <- markAnnotated (L ld cs)
      return (eq0, al, L ld' (conds cs'))
  where
    cs = toList decls
    gadt_syntax = case cs of
      []                      -> False
      (L _ ConDeclH98{}  : _) -> False
      (L _ ConDeclGADT{} : _) -> True
    conds condecls'  = case decls of
        DataTypeCons td _ -> DataTypeCons td condecls'
        NewTypeCon _     -> case condecls' of
          [decl] -> NewTypeCon decl
          _ -> panic "exacprint NewTypeCon"
-- ---------------------------------------------------------------------

instance ExactPrint (ConDecl GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

-- based on pprConDecl
  exact (ConDeclH98 { con_ext = AnnConDeclH98 tforall tdot tdarrow
                    , con_name = con
                    , con_forall = has_forall
                    , con_ex_tvs = ex_tvs
                    , con_mb_cxt = mcxt
                    , con_args = args
                    , con_modifiers = mods
                    , con_doc = doc }) = do
    mods' <- mapM markAnnotated mods
    tforall' <- if has_forall
      then markEpUniToken tforall
      else return tforall
    ex_tvs' <- mapM markAnnotated ex_tvs
    tdot' <- if has_forall
      then markEpToken tdot
      else return tdot
    mcxt' <- markAnnotated mcxt
    tdarrow' <- if (isJust mcxt)
      then markEpUniToken tdarrow
      else return tdarrow

    (con', args') <- exact_details args
    return (ConDeclH98 { con_ext = AnnConDeclH98 tforall' tdot' tdarrow'
                       , con_name = con'
                       , con_forall = has_forall
                       , con_ex_tvs = ex_tvs'
                       , con_mb_cxt = mcxt'
                       , con_args = args'
                       , con_modifiers = mods'
                       , con_doc = doc })

    where
    -- In ppr_details: let's not print the multiplicities (they are always 1, by
    -- definition) as they do not appear in an actual declaration.
      exact_details (InfixCon x t1 t2) = do
        t1' <- markAnnotated t1
        con' <- markAnnotated con
        t2' <- markAnnotated t2
        return (con', InfixCon x t1' t2')
      exact_details (PrefixCon x tys) = do
        con' <- markAnnotated con
        tys' <- mapM markAnnotated tys
        return (con', PrefixCon x tys')
      exact_details (RecCon (oc,cc) fields) = do
        con' <- markAnnotated con
        oc' <- markEpToken oc
        fields' <- markAnnotated fields
        cc' <- markEpToken cc
        return (con', RecCon (oc',cc') fields')

  -- -----------------------------------

  exact (ConDeclGADT { con_g_ext = AnnConDeclGADT ops cps dcol
                     , con_names = cons
                     , con_outer_bndrs = outer_bndrs
                     , con_inner_bndrs = inner_bndrs
                     , con_cxts = cxts, con_g_args = args
                     , con_modifiers = mods
                     , con_res_ty = res_ty, con_doc = doc }) = do
    mods' <- mapM markAnnotated mods
    cons' <- mapM markAnnotated cons
    dcol' <- markEpUniToken dcol
    epTokensToComments "(" ops
    epTokensToComments ")" cps

    outer_bndrs' <- case outer_bndrs of
      L _ (HsOuterImplicit _) -> return outer_bndrs
      _ -> markAnnotated outer_bndrs

    let ib = toInnerBindings inner_bndrs (cxts, args, res_ty)
    ib' <- markAnnotated ib
    let (inner_bndrs', (cxts', args', res_ty')) = fromInnerBindings ib'

    return (ConDeclGADT { con_g_ext = AnnConDeclGADT [] [] dcol'
                        , con_names = cons'
                        , con_outer_bndrs = outer_bndrs'
                        , con_inner_bndrs = inner_bndrs'
                        , con_cxts = cxts', con_g_args = args'
                        , con_modifiers = mods'
                        , con_res_ty = res_ty', con_doc = doc })

-- ---------------------------------------------------------------------

data InnerBindings
  = InnerMore (LHsGadtTelescope GhcPs) InnerBindings
  | InnerDone ([LHsContext GhcPs], HsConDeclGADTDetails GhcPs, LHsType GhcPs)

toInnerBindings :: [LHsGadtTelescope GhcPs]
                -> ([LHsContext GhcPs], HsConDeclGADTDetails GhcPs, LHsType GhcPs) -> InnerBindings
toInnerBindings [] inner = InnerDone inner
toInnerBindings (b:bs) inner = InnerMore b (toInnerBindings bs inner)

fromInnerBindings :: InnerBindings -> ([LHsGadtTelescope GhcPs], ([LHsContext GhcPs], HsConDeclGADTDetails GhcPs, LHsType GhcPs))
fromInnerBindings = go []
  where
    go acc (InnerMore b n) = go (b:acc) n
    go acc (InnerDone x) = (acc,x)

instance ExactPrint InnerBindings where
  getAnnotationEntry (InnerMore (L li _) _) = fromAnn li
  getAnnotationEntry (InnerDone _)          = NoEntryVal

  setAnnotationAnchor (InnerMore li n) anc ts cs = InnerMore (setAnchorAn li anc ts cs) n
  setAnnotationAnchor (InnerDone x) _ _ _ = InnerDone x

  exact (InnerMore (L li (HsGadtForAll x tele)) n) = do
    tele' <- markAnnotated tele
    n' <- markAnnotated n
    return (InnerMore (L li (HsGadtForAll x tele')) n')
  exact  (InnerMore (L l (HsGadtPar (lp, rp))) xs) = do
    lp' <- markEpToken lp
    xs' <- markAnnotated xs
    rp' <- markEpToken rp
    return (InnerMore (L l (HsGadtPar (lp',rp'))) xs')
  exact (InnerDone (cxts, args, res_ty)) = do
    cxts' <- mapM markAnnotated cxts
    args' <-
      case args of
          (PrefixConGADT x args0) -> do
            args0' <- mapM markAnnotated args0
            return (PrefixConGADT x args0')
          (RecConGADT (oc,cc,rarr) fields) -> do
            oc' <- markEpToken oc
            fields' <- markAnnotated fields
            cc' <- markEpToken cc
            rarr' <- markEpUniToken rarr
            return (RecConGADT (oc',cc',rarr') fields')
    res_ty' <- markAnnotated res_ty
    return (InnerDone (cxts', args', res_ty'))

-- ---------------------------------------------------------------------

instance ExactPrint Void where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact x = return x

-- ---------------------------------------------------------------------

instance ExactPrintTVFlag flag => ExactPrint (HsOuterTyVarBndrs flag GhcPs) where
  getAnnotationEntry (HsOuterImplicit _) = NoEntryVal
  getAnnotationEntry (HsOuterExplicit an _) = fromAnn an

  setAnnotationAnchor (HsOuterImplicit a) _ _ _ = HsOuterImplicit a
  setAnnotationAnchor (HsOuterExplicit an a) anc ts cs = HsOuterExplicit (setAnchorEpa an anc ts cs) a

  exact b@(HsOuterImplicit _) = pure b
  exact (HsOuterExplicit (EpAnn l (f,d) cs) bndrs) = do
    f' <- markEpUniToken f
    bndrs' <- mapM markAnnotated bndrs
    d' <- markEpToken d
    return (HsOuterExplicit (EpAnn l (f',d') cs) bndrs')

-- ---------------------------------------------------------------------

instance ExactPrint (HsConDeclRecField GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsConDeclRecField _ names ftype) = do
    names' <- mapM markAnnotated names
    ftype' <- markAnnotated ftype
    return (HsConDeclRecField noExtField names' ftype')

-- ---------------------------------------------------------------------

instance ExactPrint (FieldOcc GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (FieldOcc x n) = do
      n' <- markAnnotated n
      return (FieldOcc x n')

-- ---------------------------------------------------------------------

instance ExactPrint (HsConDeclField GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact cdf@(CDF { cdf_ext, cdf_bang, cdf_multiplicity, cdf_type }) = do
    (mult, (an, t)) <- markModifiedFunArrOf cdf_multiplicity ((,) <$> exactBang cdf_ext cdf_bang <*> markAnnotated cdf_type)
    return (cdf { cdf_ext = an, cdf_multiplicity = mult, cdf_type = t })

markModifiedFunArrOf :: (Monad m, Monoid w, ExactPrint a)
                     => HsModifiedFunArrOf a GhcPs
                     -> EP w m b
                     -> EP w m (HsModifiedFunArrOf a GhcPs, b)
markModifiedFunArrOf (HsModifiedFunArr _ mods arr) tyM = do
  ty' <- if isColon then pure (Left ()) else Right <$> tyM
  mods' <- mapM markAnnotated mods
  arr' <- case arr of
    HsStandardArr (EpArrow a) -> HsStandardArr . EpArrow <$> markEpUniToken a
    HsStandardArr (EpColon c) -> HsStandardArr . EpColon <$> markEpUniToken c
    HsLinearArr a -> HsLinearArr <$> markEpToken a
  ty'' <- either (\() -> tyM) pure ty'
  return (HsModifiedFunArr noExtField mods' arr', ty'')
 where
  -- `tyM` is the type "on the left" of the arrow, but that means it comes on
  -- the right if the arrow is a colon. That is, it's t in `t -> a`, `t ⊸ a`, or
  -- `{ x :: t }`.
  isColon = case arr of
    HsStandardArr (EpArrow _) -> False
    HsStandardArr (EpColon _) -> True
    HsLinearArr _ -> False

exactBang :: (Monoid w, Monad m) => XConDeclField GhcPs -> SrcStrictness -> EP w m (XConDeclField GhcPs)
exactBang ((o,c,tk), mt) str = do
  (o',c') <-
    case mt of
      NoSourceText -> return (o,c)
      SourceText src -> do
        debugM $ "HsBangTy: src=" ++ showAst src
        o' <- printStringAtAA o (unpackFS src)
        c' <- markEpToken c
        return (o',c')
  tk' <-
    case str of
      SrcLazy     -> printStringAtAA tk "~"
      SrcStrict   -> printStringAtAA tk "!"
      NoSrcStrict -> return tk
  return ((o',c',tk'), mt)

-- ---------------------------------------------------------------------

instance ExactPrint t => ExactPrint (HsModifierOf t GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact (HsModifier pct t) = do
    pct' <- markEpToken pct
    t' <- markAnnotated t
    return (HsModifier pct' t')

-- ---------------------------------------------------------------------

instance Typeable p => ExactPrint (CType (GhcPass p)) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (CType ext mh ct) = do
    let stp  = cTypeSourceText ext
        stct = cTypeOtherText  ext
        AnnCType o c l1 l2 = cTypeAnn ext
    o' <- markAnnOpen'' o stp "{-# CTYPE"
    l1' <- case mh of
             Nothing -> return l1
             Just (Header srcH _h) ->
               printStringAtAA l1 (toSourceTextWithSuffix srcH "" "")
    l2' <- printStringAtAA l2 (toSourceTextWithSuffix stct (unpackHText ct) "")
    c' <- markEpToken c
    return (CType (ext { cTypeAnn = AnnCType o' c' l1' l2' }) mh ct)

-- ---------------------------------------------------------------------

instance ExactPrint (SourceText, HText) where
  -- We end up at the right place from the Located wrapper
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (st, rn)
    = printStringAdvance (toSourceTextWithSuffix st (unpackHText rn) "")
      >> return (st, rn)


-- =====================================================================
-- LocatedL instances start --
--
-- Each is dealt with specifically, as they have
-- different wrapping annotations in the al_rest zone.
--
-- In future, the annotation could perhaps be improved, with an
-- 'al_pre' and 'al_post' set of annotations to be simply sorted and
-- applied.
-- ---------------------------------------------------------------------

instance (ExactPrint (Match GhcPs (LocatedA (body GhcPs))))
   => ExactPrint [LocatedA (Match GhcPs (LocatedA (body GhcPs)))] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact a = do
    debugM $ "LocatedL [LMatch"
    a' <- mapM markAnnotated a
    return a'

instance ExactPrint [LocatedA (StmtLR GhcPs GhcPs (LocatedA (HsExpr GhcPs)))] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact stmts = do
    debugM $ "LocatedL [ExprLStmt"
    case snocView stmts of
      Just (initStmts, ls@(L _ (LastStmt _ _body _ _))) -> do
        debugM $ "LocatedL [ExprLStmt: snocView"
        ls' <- markAnnotated ls
        initStmts' <- markAnnotated initStmts
        return (initStmts' ++ [ls'])
      _ -> do
        stmts' <- mapM markAnnotated stmts
        return stmts'

-- TODO: harmonise with prior, on payload
instance ExactPrint [LocatedA (StmtLR GhcPs GhcPs (LocatedA (HsCmd GhcPs)))] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact stmts = do
    debugM $ "LocatedL [ExprLStmt"
    case snocView stmts of
      Just (initStmts, ls@(L _ (LastStmt _ _body _ _))) -> do
        debugM $ "LocatedL [ExprLStmt: snocView"
        ls' <- markAnnotated ls
        initStmts' <- mapM markAnnotated initStmts
        return (initStmts' ++ [ls'])
      _ -> do
        stmts' <- mapM markAnnotated stmts
        return stmts'

instance ExactPrint [Located HsDocStringChunk] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact fs = mapM markAnnotated fs

instance ExactPrint [LocatedA (HsExpr GhcPs)] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact es = mapM markAnnotated es

instance ExactPrint [LocatedA (Pat GhcPs)] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact ps = mapM markAnnotated ps

instance ExactPrint [LocatedA (HsType GhcPs)] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact ps = mapM markAnnotated ps

instance ExactPrint [LocatedA (HsConDeclRecField GhcPs)] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact fs = mapM markAnnotated fs

instance ExactPrint [LocatedA (ConDecl GhcPs)] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact ds = mapM markAnnotated ds

instance ExactPrint [RecordPatSynField GhcPs] where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a
  exact fs = mapM markAnnotated fs


-- ---------------------------------------------------------------------
-- LocatedL instances end --
-- =====================================================================

instance ExactPrint (IE GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (IEVar depr ln doc) = do
    depr' <- markAnnotated depr
    ln' <- markAnnotated ln
    doc' <- markAnnotated doc
    return (IEVar depr' ln' doc')
  exact (IEThingAbs depr thing doc) = do
    depr' <- markAnnotated depr
    thing' <- markAnnotated thing
    doc' <- markAnnotated doc
    return (IEThingAbs depr' thing' doc')
  exact (IEThingAll x ns_spec thing doc) = do
    depr' <- markAnnotated (ieta_warning x)
    thing' <- markAnnotated thing
    op' <- markEpToken (ieta_tok_lpar x)
    ns_spec' <- markAnnotated ns_spec
    dd' <- markEpToken (ieta_tok_wc x)
    cp' <- markEpToken (ieta_tok_rpar x)
    doc' <- markAnnotated doc
    let x' = IEThingAllExt depr' op' dd' cp'
    return (IEThingAll x' ns_spec' thing' doc')

  exact (IEThingWith (depr, (op,dd,c,cp)) thing wc withs doc) = do
    depr' <- markAnnotated depr
    thing' <- markAnnotated thing
    op' <- markEpToken op
    (dd',c', wc', withs') <-
      case wc of
        NoIEWildcard -> do
          withs'' <- mapM markAnnotated withs
          return (dd, c, wc, withs'')
        IEWildcard pos -> do
          let (bs, as) = splitAt pos withs
          bs' <- mapM markAnnotated bs
          dd' <- markEpToken dd
          c' <- markEpToken c
          as' <- mapM markAnnotated as
          return (dd',c', wc, bs'++as')
    cp' <- markEpToken cp
    doc' <- markAnnotated doc
    return (IEThingWith (depr', (op',dd',c',cp')) thing' wc' withs' doc')

  exact (IEModuleContents (depr, an) m) = do
    depr' <- markAnnotated depr
    an0 <- markEpToken an
    m' <- markAnnotated m
    return (IEModuleContents (depr', an0) m')

  exact (IEWholeNamespace (IEWholeNamespaceExt depr tk_wc names) ns_spec) = do
    depr' <- markAnnotated depr
    ns_spec' <- markAnnotated ns_spec
    tk_wc' <- markEpToken tk_wc
    return (IEWholeNamespace (IEWholeNamespaceExt depr' tk_wc' names) ns_spec')

  -- These three exist to not error out, but are no-ops The contents
  -- appear as "normal" comments too, which we process instead.
  exact (IEGroup x lev doc) = do
    return (IEGroup x lev doc)
  exact (IEDoc x doc) = do
    return (IEDoc x doc)
  exact (IEDocNamed x str) = do
    return (IEDocNamed x str)

-- ---------------------------------------------------------------------

instance ExactPrint (IEWrappedName GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (IEName x n) = do
    n' <- markAnnotated n
    return (IEName x n')
  exact (IEDefault r n) = do
    r' <- markEpToken r
    n' <- markAnnotated n
    return (IEDefault r' n')
  exact (IEPattern r n) = do
    r' <- markEpToken r
    n' <- markAnnotated n
    return (IEPattern r' n')
  exact (IEType r n) = do
    r' <- markEpToken r
    n' <- markAnnotated n
    return (IEType r' n')
  exact (IEData r n) = do
    r' <- markEpToken r
    n' <- markAnnotated n
    return (IEData r' n')

-- ---------------------------------------------------------------------

instance ExactPrint (Pat GhcPs) where
  getAnnotationEntry _ = NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (WildPat w) = do
    anchor' <- getAnchorU
    debugM $ "WildPat:anchor'=" ++ show anchor'
    _ <- printStringAtRs anchor' "_"
    return (WildPat w)
  exact (VarPat x n) = do
    -- The parser inserts a placeholder value for a record pun rhs. This must be
    -- filtered.
    let pun_RDR = "pun-right-hand-side"
    n' <- if (showPprUnsafe n /= pun_RDR)
      then markAnnotated n
      else return n
    return (VarPat x n')
  exact (LazyPat an pat) = do
    an0 <- markEpToken an
    pat' <- markAnnotated pat
    return (LazyPat an0 pat')
  exact (AsPat at n pat) = do
    n' <- markAnnotated n
    at' <- markEpToken at
    pat' <- markAnnotated pat
    return (AsPat at' n' pat')
  exact (ParPat (lpar, rpar) pat) = do
    lpar' <- markEpToken lpar
    pat' <- markAnnotated pat
    rpar' <- markEpToken rpar
    return (ParPat (lpar', rpar') pat')

  exact (BangPat an pat) = do
    an0 <- markEpToken an
    pat' <- markAnnotated pat
    return (BangPat an0 pat')

  exact (ListPat (os,cs) pats) = do
    os' <- markEpToken os
    pats' <- mapM markAnnotated pats
    cs' <- markEpToken cs
    return (ListPat (os',cs') pats')

  exact (TuplePat an pats boxity) = do
    an0 <- markOpeningParen an
    pats' <- mapM markAnnotated pats
    an1 <- markClosingParen an0
    return (TuplePat an1 pats' boxity)

  exact (SumPat an pat alt arity) = do
    an0 <- markLensFun an lsumPatParens markOpeningParen
    an1 <- markLensFun an0 lsumPatVbarsBefore (\locs -> mapM markEpToken locs)
    pat' <- markAnnotated pat
    an2 <- markLensFun an1 lsumPatVbarsAfter (\locs -> mapM markEpToken locs)
    an3 <- markLensFun an2 lsumPatParens markClosingParen
    return (SumPat an3 pat' alt arity)

  exact (OrPat an pats) = do
    pats' <- mapM markAnnotated (NE.toList pats)
    return (OrPat an (NE.fromList pats'))

  exact (ConPat x con details) = do
    (con', details') <- exactUserCon con details
    return (ConPat x con' details')
  exact (ViewPat tokarr expr pat) = do
    expr' <- markAnnotated expr
    an0 <- markEpUniToken tokarr
    pat' <- markAnnotated pat
    return (ViewPat an0 expr' pat')
  exact (SplicePat x splice) = do
    splice' <- markAnnotated splice
    return (SplicePat x splice')
  exact p@(LitPat _ lit) = printStringAdvance (hsLit2String lit) >> return p
  exact p@(QualLitPat _ lit) = printStringAdvance (hsQualLit2String lit) >> return p
  exact (NPat an ol mn z) = do
    an0 <- if (isJust mn)
      then markEpToken an
      else return an
    ol' <- markAnnotated ol
    return (NPat an0 ol' mn z)

  exact (NPlusKPat an n k lit2 a b) = do
    n' <- markAnnotated n
    an' <- markEpToken an
    k' <- markAnnotated k
    return (NPlusKPat an' n' k' lit2 a b)

  exact (SigPat an pat sig) = do
    pat' <- markAnnotated pat
    an0 <- markEpUniToken an
    sig' <- markAnnotated sig
    return (SigPat an0 pat' sig')

  exact (EmbTyPat toktype tp) = do
    toktype' <- markEpToken toktype
    tp' <- markAnnotated tp
    return (EmbTyPat toktype' tp')

  exact (InvisPat (tokat, spec) tp) = do
    tokat' <- markEpToken tokat
    tp' <- markAnnotated tp
    pure (InvisPat (tokat', spec) tp')

  exact (ModifiedPat x mods pat) = do
    mods' <- mapM markAnnotated mods
    pat' <- markAnnotated pat
    return (ModifiedPat x mods' pat')

-- ---------------------------------------------------------------------

instance ExactPrint (HsPatSigType GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsPS an ty) = do
    ty' <- markAnnotated ty
    return (HsPS an ty')

instance ExactPrint (HsTyPat GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact (HsTP an ty) = do
    ty' <- markAnnotated ty
    return (HsTP an ty')

-- ---------------------------------------------------------------------

instance ExactPrint (HsOverLit GhcPs) where
  getAnnotationEntry = const NoEntryVal
  setAnnotationAnchor a _ _ _ = a

  exact ol = case getOverloadedLiteralSourceText $ ol_val ol of
    SourceText s -> printStringAdvance (unpackFS s) >> return ol
    NoSourceText -> return ol

getOverloadedLiteralSourceText :: OverLitVal (GhcPass p) -> SourceText
getOverloadedLiteralSourceText = \case
  HsIntegral   iLit -> il_text iLit
  HsFractional fLit -> fl_text fLit
  HsIsString   sLit -> stringLitSourceText sLit

-- ---------------------------------------------------------------------

hsLit2String :: HsLit GhcPs -> String
hsLit2String lit =
  case lit of
    HsChar       src v   -> toSourceTextWithSuffix src v ""
    HsCharPrim   src p   -> toSourceTextWithSuffix src p ""
    HsString     src v   -> toSourceTextWithSuffix src v ""
    HsStringPrim src v   -> toSourceTextWithSuffix src v ""
    HsIntPrim    src v   -> toSourceTextWithSuffix src v ""
    HsWordPrim   src v   -> toSourceTextWithSuffix src v ""
    HsInt8Prim   src v   -> toSourceTextWithSuffix src v ""
    HsInt16Prim  src v   -> toSourceTextWithSuffix src v ""
    HsInt32Prim  src v   -> toSourceTextWithSuffix src v ""
    HsInt64Prim  src v   -> toSourceTextWithSuffix src v ""
    HsWord8Prim  src v   -> toSourceTextWithSuffix src v ""
    HsWord16Prim src v   -> toSourceTextWithSuffix src v ""
    HsWord32Prim src v   -> toSourceTextWithSuffix src v ""
    HsWord64Prim src v   -> toSourceTextWithSuffix src v ""
    HsFloatPrim  _ fl@(FL{fl_text = src }) -> toSourceTextWithSuffix src fl "#"
    HsDouble     _ fl@(FL{fl_text = src }) -> toSourceTextWithSuffix src fl ""
    HsDoublePrim _ fl@(FL{fl_text = src }) -> toSourceTextWithSuffix src fl "##"
    HsNatural    _ il@(IL{il_text = src }) -> toSourceTextWithSuffix src (il_value il) ""
    HsInt        _ il@(IL{il_text = src }) -> toSourceTextWithSuffix src (il_value il) ""

hsQualLit2String :: HsQualLit GhcPs -> String
hsQualLit2String QualLit{..} = hsModuleNameString ql_mod ++ "." ++ fromVal ql_val
  where
    fromVal = \case
      HsQualString src fs -> toSourceTextWithSuffix src fs ""

toSourceTextWithSuffix :: (Show a) => SourceText -> a -> String -> String
toSourceTextWithSuffix (NoSourceText)    alt suffix = show alt ++ suffix
toSourceTextWithSuffix (SourceText txt) _alt suffix = unpackFS txt ++ suffix

sourceTextToString :: SourceText -> String -> String
sourceTextToString NoSourceText alt   = alt
sourceTextToString (SourceText txt) _ = unpackFS txt

-- ---------------------------------------------------------------------

exactUserCon :: (Monad m, Monoid w, ExactPrint con)
  => con -> HsConPatDetails GhcPs
  -> EP w m (con, HsConPatDetails GhcPs)
exactUserCon c (InfixCon x p1 p2) = do
  p1' <- markAnnotated p1
  c' <- markAnnotated c
  p2' <- markAnnotated p2
  return (c', InfixCon x p1' p2')
exactUserCon c details = do
  c' <- markAnnotated c
  details' <- exactConArgs details
  return (c', details')

exactConArgs :: (Monad m, Monoid w)
  => HsConPatDetails GhcPs -> EP w m (HsConPatDetails GhcPs)
exactConArgs (PrefixCon x pats) = do
  pats' <- mapM markAnnotated pats
  return (PrefixCon x pats')
exactConArgs (InfixCon x p1 p2) = do
  p1' <- markAnnotated p1
  p2' <- markAnnotated p2
  return (InfixCon x p1' p2')
exactConArgs (RecCon x rpats) = do
  rpats' <- markAnnotated rpats
  return (RecCon x rpats')

-- ---------------------------------------------------------------------

entryFromLocatedA :: (HasTrailing ann) => LocatedAn ann a -> Entry
entryFromLocatedA (L la _) = fromAnn la

-- =====================================================================
-- Utility stuff
-- ---------------------------------------------------------------------

-- |This should be the final point where things are mode concrete,
-- before output.
-- NOTE: despite the name, this is the ghc-exactprint final output for
-- the PRINT phase.
printStringAtLsDelta :: (Monad m, Monoid w) => DeltaPos -> String -> EP w m ()
printStringAtLsDelta cl s = do
  p <- getPosP
  colOffset <- getLayoutOffsetP
  if isGoodDeltaWithOffset cl colOffset
    then do
      printStringAt (undelta p cl colOffset) s
      p' <- getPosP
      d <- getPriorEndD
      debugM $ "printStringAtLsDelta:(pos,p,p',d,colOffset,s):" ++ show (undelta p cl colOffset,p,p',d,colOffset,s)
    else return () `debug` ("printStringAtLsDelta:bad delta for (mc,s):" ++ show (cl,s))

-- ---------------------------------------------------------------------

isGoodDeltaWithOffset :: DeltaPos -> LayoutStartCol -> Bool
isGoodDeltaWithOffset dp colOffset = isGoodDelta (deltaPos l c)
  where (l,c) = undelta (0,0) dp colOffset

-- | Print a comment, using the current layout offset to convert the
-- @DeltaPos@ to an absolute position.
printQueuedComment :: (Monad m, Monoid w) => Comment -> DeltaPos -> EP w m ()
printQueuedComment Comment{commentContents} dp = do
  p <- getPosP
  d <- getPriorEndD
  colOffset <- getLayoutOffsetP
  let (dr,dc) = undelta (0,0) dp colOffset
  -- do not lose comments against the left margin
  when (isGoodDelta (deltaPos dr (max 0 dc))) $ do
    printCommentAt (undelta p dp colOffset) commentContents
  p' <- getPosP
  d' <- getPriorEndD
  debugM $ "printQueuedComment: (p,p',d,d')=" ++ show (p,p',d,d')
  debugM $ "printQueuedComment: (p,p',dp,colOffset,undelta)=" ++ show (p,p',dp,colOffset,undelta p dp colOffset)

------------------------------------------------------------------------


{-
Note [ExactPrint DeltaPos usage]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Conceptually exact printing has two phases, the first to traverse the
original as-parsed ParseSource which has absolute locations in it, and
to convert these absolute locations into relative ones.

This makes use of EpaLocation (simplified for explanation)

  data EpaLocation a = EpaSpan SrcSpan
                     | EpaDelta SrcSpan DeltaPos [LEpaComment]

The parser inserts EpaSpan with a concrete SrcSpan value, the relative
version ends up with EpaDelta, recording the original span as well as
any preceding comments and the DeltaPos from the prior output to the
thing having an EpaLocation.

  data DeltaPos
    = SameLine { deltaColumn :: Int }
    | DifferentLine
        { deltaLine   :: Int, -- ^ deltaLine should always be > 0
          deltaColumn :: Int
        }

We will call the thing being printed at the EpaLocation an "item" in
the rest of the explanation.

If the item location ends up on the same line as the prior output, the
SameLine constructor gives the number of spaces from the end of prior
output to the start of the item output.

If it is on a different line, the DifferentLine constructor captures
the number of lines to advance in deltaLine, and is always positive.
The deltaColumn has a more complex usage.

DifferentLine.deltaColumn captures the starting column on the new line
as an offset from the current recorded layout offset.

Conceptully, the layout offset is captured at the point when the
lexer/parser opens new layout.

This means that SameLine.deltaColumn and DifferentLine.deltaColumn
have completely different interpretations, and should be given
different names to make the distinction clearer.

This definition of DeltaPos allows us to move a given syntax item to
another place, with different starting indentation, but still preserve
the internal layout properties.

e.g. if we have

  x = let
        a = 3
      in a

And we move x into a where clause of y, giving

  y = x + k
    where
      k = 2
      x = let
            a = 3
          in a

The move is of a top level declaration, with an appropriate entry
DeltaPos, and all the nested layout will still be rendered correctly
be exact printing, because the DifferentLine deltaColumn records the
start of a fresh line relative to the current layout start column.

-}

{-
Note [ExactPrint two process printing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Note [ExactPrint DeltaPos usage] explains how DeltaPos is used to
capture starting positions for printing relative to layout.

This Note is about how the exact printing process keeps track of
layout, so it can capture the appropriate delta position and make use
of it when printing.

If we consider the example from the prior note

  x = let
        a = 3
      in a

the 'let' statement is captured in an HsLet constructor.

The start of the exact printing function for HsLet has

  exact (HsLet (tkLet, tkIn) binds e) = do
    setLayoutBoth $ do -- Make sure the 'in' gets indented too

The 'setLayoutBoth' function kicks off the exact print bookkeeping for
layout.

The exact print process operates as two parallel processes. The first
one converts the absolute EpaLocation values to delta ones, and the
second prints using these deltas. These run concurrently, and the
exact print state (EPState) keeps separate tracking variables for each
phase.

When printing an unmodified ParsedSource this is wasteful, but if any
part of the source has been modified, and "stitched in" using
EpaLocation.EpaDelta for the start of the new part, this allows the
new part to be seamlessly printed with appropriate layout for the
new/moved part.

The key state fields for this are

  pPos :: Pos
  dPriorEndPosition :: Pos

The 'd' prefix identifies a field as belonging to the first, delta,
process, the 'p' prefix identifies it as belonging to the print
process.

'dPriorEndPosition' keeps track of where the output of the prior
"original source" item ended.

'pPos' is the location that the next printed output will occur at.
When printing of an item is complete, this will be after the end of
the item output, but it is advanced when emitting whitespace to get to
the required print position

When printing unchanged source, these two variables will carry aligned
locations. The difference comes when the source is modified, as per
the prior note, and an item is inserted elsewhere in the ast tree.

For the modified ast from the prior example

  y = x + k
    where
      k = 2
      x = let         -- This bind has a DeltaPos with DifferentLine 1 0
            a = 3
          in a

The 'x = ...' bind has an EpaLocation with DifferentLine 1 0, meaning
it is printed one line down and 0 cols across from the current layout
location, which aligns with the start of the 'k = 2' bind.

The original concrete SrcSpan locations for the start of the 'let' and
'in' tokens are unchanged, as is the location of the 'a' in 'a = 3'.

But when the exact printing processes the DeltaPos for the 'x = ...'
bind, it keeps the current print position (pPos), but updates the
dPriorEndPosition to be the end of the first thing printed ('x'), from
its original ast location.

So while printing the moved item, the delta phase variables move
relative to the original source locations, calculate an appropriate
DeltaPos to be used when printing, which is then immediately used by
the printing phase.

This two concurrent process mechanism means we can print an ast having
the original concrete source, or any combination of original concrete
source and spliced in other parts, or an ast having delta locations
throughout.
-}

{-
Note [ExactPrint Layout bookkeeping]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The prior Note [ExactPrint two process printing] describes the delta
and print processes which run concurrently while printing.

This one describes how layout is managed.

The EPState variable has a layout frame stack for each of the delta
and print phases.

  pLayout :: [LayoutFrame]
  dLayout :: [LayoutFrame]

where

  data LayoutFrame = LayoutFrame
    { lfSaved    :: LayoutStartCol
    , lfResolved :: Maybe LayoutStartCol
    }

-}

effectiveLayout :: [LayoutFrame] -> LayoutStartCol
effectiveLayout (f:_) = fromMaybe (lfSaved f) (lfResolved f)
effectiveLayout [] = LayoutStartCol 1

popLayoutStack :: [LayoutFrame] -> [LayoutFrame]
popLayoutStack (_:rest) = rest
popLayoutStack [] = []

queryLayoutStack :: [LayoutFrame] -> Bool
queryLayoutStack (f:_) = isNothing (lfResolved f)
queryLayoutStack [] = False


-- | Work down the stack filling in the resolved layout column for all
-- so-far-unresolved ones. These can only be in the prefix of the
-- list.
resolveLayoutStack :: [LayoutFrame] -> LayoutStartCol -> [LayoutFrame]
resolveLayoutStack (f:rest) c =
  case lfResolved f of
    Nothing -> f { lfResolved = Just c } : resolveLayoutStack rest c
    Just _  -> f:rest
resolveLayoutStack [] _ = []

setLayoutBoth :: (Monad m, Monoid w) => EP w m a -> EP w m a
setLayoutBoth action = do
  oldLHS <- getLayoutOffsetD
  oldAnchorOffset <- getLayoutOffsetP
  debugM $ "setLayoutBoth: (oldLHS,oldAnchorOffset)=" ++ show (oldLHS,oldAnchorOffset)
  modify (\a -> a { dLayout = (LayoutFrame (effectiveLayout (dLayout a)) Nothing:dLayout a)
                  , pLayout = (LayoutFrame (effectiveLayout (pLayout a)) Nothing:pLayout a)} )
  let reset = do
        debugM $ "pushLayout:reset: (oldLHS,oldAnchorOffset)=" ++ show (oldLHS,oldAnchorOffset)
        modify (\a -> a { dLayout = popLayoutStack (dLayout a)
                        , pLayout = popLayoutStack (pLayout a) })
  action <* reset

------------------------------------------------------------------------

getPosP :: (Monad m, Monoid w) => EP w m Pos
getPosP = gets pPos

setPosP :: (Monad m, Monoid w) => Pos -> EP w m ()
setPosP l = do
  debugM $ "setPosP:" ++ show l
  modify (\s -> s {pPos = l})

-- ---------------------------------------------------------------------

--------

-- | Start a new layout frame, with the anchor for the items to be
--   printed for this layout
pushListLayout :: (Monad m, Monoid w) => EpaLocation -> EP w m ()
pushListLayout d = do
  debugM $ "pushListLayout:" ++ showAst d
  modify (\s -> s { uListLayout = (ListLayoutFrame (Just d) Nothing):uListLayout s })
  stack <- gets uListLayout
  debugM $ "pushListLayout:stack" ++ showAst stack

-- | One-shot read of the layout list anchor, so it can be updated on the first
-- print where it is active
getListLayoutAnchor :: (Monad m, Monoid w) => EP w m (Maybe EpaLocation)
getListLayoutAnchor = do
  r <- peekListLayoutAnchor
  debugM $ "getListLayoutAnchor:" ++ showAst r
  let reset [] = []
      reset (ListLayoutFrame _ rr:t) = (ListLayoutFrame Nothing rr):t
  modify (\s -> s { uListLayout = reset (uListLayout s) })
  return r

peekListLayoutAnchor :: (Monad m, Monoid w) => EP w m (Maybe EpaLocation)
peekListLayoutAnchor = do
  let val [] = Nothing
      val (ListLayoutFrame a _:_) = a
  stack <- gets uListLayout
  debugM $ "peeklistlayoutanchor:stack:" ++ showAst stack
  debugM $ "peeklistlayoutanchor:val:" ++ showAst (val stack)
  return (val stack)


setListLayoutReturn :: (Monad m, Monoid w) => EpaLocation -> EP w m ()
setListLayoutReturn d = do
  debugM $ "setListLayoutReturn:" ++ showAst d
  -- TODO:AZ: do we need to gate this so it only updates a Nothing?
  let update [] = []
      update (ListLayoutFrame a _:t) = ListLayoutFrame a (Just d):t
  modify (\s -> s { uListLayout = update (uListLayout s) })
  stack <- gets uListLayout
  debugM $ "setListLayoutReturn:stack:" ++ showAst stack

-- | Ends a layout frame, returning the anchor if it has been updated
-- | to be a delta
popListLayout :: (Monad m, Monoid w) => EP w m (Maybe EpaLocation)
popListLayout = do
  let pop [] = []
      pop (_:t) = t
  cur <- gets uListLayout
  let r = case cur of
            (h:_) -> llfAnchorReturn h
            [] -> Nothing
  modify (\s -> s { uListLayout = pop (uListLayout s) })
  debugM $ "popListLayout:r" ++ showAst r
  stack <- gets uListLayout
  debugM $ "popListLayout:stack:" ++ showAst stack
  return r

-- ---------------------------------------------------------------------

getPriorEndD :: (Monad m, Monoid w) => EP w m Pos
getPriorEndD = gets dPriorEndPosition

getAnchorU :: (Monad m, Monoid w) => EP w m RealSrcSpan
getAnchorU = gets uAnchorSpan

getAcceptSpan ::(Monad m, Monoid w) => EP w m Bool
getAcceptSpan = gets pAcceptSpan

setAcceptSpan ::(Monad m, Monoid w) => Bool -> EP w m ()
setAcceptSpan f =
  modify (\s -> s { pAcceptSpan = f })

setPriorEndD :: (Monad m, Monoid w) => Pos -> EP w m ()
setPriorEndD pe = do
  setPriorEndNoLayoutD pe

setPriorEndNoLayoutD :: (Monad m, Monoid w) => Pos -> EP w m ()
setPriorEndNoLayoutD pe = do
  debugM $ "setPriorEndNoLayoutD:pe=" ++ show pe
  modify (\s -> s { dPriorEndPosition = pe })

setPriorEndASTD :: (Monad m, Monoid w) => RealSrcSpan -> EP w m ()
setPriorEndASTD pe = setPriorEndASTPD (rs2range pe)

setPriorEndASTPD :: (Monad m, Monoid w) => (Pos,Pos) -> EP w m ()
setPriorEndASTPD pe@(fm,to) = do
  debugM $ "setPriorEndASTD:pe=" ++ show pe
  setLayoutStartD (snd fm)
  modify (\s -> s { dPriorEndPosition = to } )

setLayoutStartD :: (Monad m, Monoid w) => Int -> EP w m ()
setLayoutStartD p = do
  dMarkLayout <- queryLayoutStack <$> gets dLayout
  when dMarkLayout $ do
    debugM $ "setLayoutStartD: setting dLHS=" ++ show p
    modify (\s -> s { dLayout = resolveLayoutStack (dLayout s) (LayoutStartCol p)})

getLayoutOffsetD :: (Monad m, Monoid w) => EP w m LayoutStartCol
getLayoutOffsetD = effectiveLayout <$> gets dLayout

setAnchorU :: (Monad m, Monoid w) => RealSrcSpan -> EP w m ()
setAnchorU rss = do
  debugM $ "setAnchorU:" ++ show (rs2range rss)
  modify (\s -> s { uAnchorSpan = rss })

getEofPos :: (Monad m, Monoid w) => EP w m (Maybe (RealSrcSpan, RealSrcSpan))
getEofPos = gets epEof

setEofPos :: (Monad m, Monoid w) => Maybe (RealSrcSpan, RealSrcSpan) -> EP w m ()
setEofPos l = modify (\s -> s {epEof = l})

-- ---------------------------------------------------------------------

getUnallocatedComments :: (Monad m, Monoid w) => EP w m [Comment]
getUnallocatedComments = gets epComments

putUnallocatedComments :: (Monad m, Monoid w) => [Comment] -> EP w m ()
putUnallocatedComments !cs = modify (\s -> s { epComments = cs } )

-- | Push a fresh stack frame for the applied comments gatherer
pushAppliedComments  :: (Monad m, Monoid w) => EP w m ()
pushAppliedComments = do
  debugM "pushAppliedComments"
  modify (\s -> s { epCommentsApplied = []:(epCommentsApplied s) })

-- | Return the comments applied since the last call
-- takeAppliedComments, and clear them, not popping the stack
takeAppliedComments :: (Monad m, Monoid w) => EP w m [Comment]
takeAppliedComments = do
  !ccs <- gets epCommentsApplied
  case ccs of
    [] -> do
      modify (\s -> s { epCommentsApplied = [] })
      return []
    h:t -> do
      modify (\s -> s { epCommentsApplied = []:t })
      debugM $ "takeAppliedComments:h=" ++ showAst (reverse h)
      return (reverse h)

-- | Return the comments applied since the last call
-- takeAppliedComments, and clear them, popping the stack
takeAppliedCommentsPop :: (Monad m, Monoid w) => EP w m [Comment]
takeAppliedCommentsPop = do
  !ccs <- gets epCommentsApplied
  case ccs of
    [] -> do
      modify (\s -> s { epCommentsApplied = [] })
      return []
    h:t -> do
      modify (\s -> s { epCommentsApplied = t })
      debugM $ "takeAppliedCommentsPop:h=" ++ showAst (reverse h)
      return (reverse h)

-- | Mark a comment as being applied.  This is used to update comments
-- when doing delta processing
applyComment :: (Monad m, Monoid w) => Comment -> EP w m ()
applyComment c = do
  !ccs <- gets epCommentsApplied
  case ccs of
    []    -> modify (\s -> s { epCommentsApplied = [[c]] } )
    (h:t) -> modify (\s -> s { epCommentsApplied = (c:h):t } )

getLayoutOffsetP :: (Monad m, Monoid w) => EP w m LayoutStartCol
getLayoutOffsetP = effectiveLayout <$> gets pLayout

setLayoutOffsetP :: (Monad m, Monoid w) => LayoutStartCol -> EP w m ()
setLayoutOffsetP c = do
  debugM $ "setLayoutOffsetP:" ++ show c
  modify (\s -> s { pLayout = resolveLayoutStack (pLayout s) c})


-- ---------------------------------------------------------------------

advance :: (Monad m, Monoid w) => DeltaPos -> EP w m ()
advance dp = do
  p <- getPosP
  colOffset <- getLayoutOffsetP
  debugM $ "advance:(p,dp,colOffset,ws)=" ++ show (p,dp,colOffset,undelta p dp colOffset)
  if isGoodDelta dp
    then do
      printWhitespace (undelta p dp colOffset)
      -- Sync point. We only call advance as we start the sub-span
      -- processing, so force the dPriorEndPosition to ???
      p0 <- getPosP
      d <- getPriorEndD
      r <- getAnchorU
      setPriorEndD (fst $ rs2range r)
      debugM $ "advance:after: (posp, posd, posd')=" ++ show (p0,d,fst $ rs2range r)
    else
      return ()

-- ---------------------------------------------------------------------

adjustDeltaForOffsetM :: (Monad m, Monoid w) => DeltaPos -> EP w m DeltaPos
adjustDeltaForOffsetM dp = do
  colOffset <- getLayoutOffsetD
  return (adjustDeltaForOffset colOffset dp)

-- ---------------------------------------------------------------------
-- Printing functions

printString :: (Monad m, Monoid w) => Bool -> String -> EP w m ()
printString layout str = do
  pMarkLayout <- queryLayoutStack <$> gets pLayout
  EPState{pPos = (_,c) } <- get
  EPOptions{epTokenPrint, epWhitespacePrint} <- ask
  when (pMarkLayout && layout) $ do
    debugM $ "printString: setting pLHS to " ++ show c
    setLayoutOffsetP (LayoutStartCol c)

  -- Advance position, taking care of any newlines in the string
  let strDP = dpFromString str
      cr = getDeltaLine strDP
  p <- getPosP
  d <- getPriorEndD
  colOffsetP <- getLayoutOffsetP
  colOffsetD <- getLayoutOffsetD
  -- debugM $ "printString:(p,colOffsetP,strDP,cr)="  ++ show (p,colOffsetP,strDP,cr)
  if cr == 0
    then do
      setPosP      (undelta p strDP colOffsetP)
      setPriorEndD (undelta d strDP colOffsetD)
    else do
      setPosP      (undelta p strDP 1)
      setPriorEndD (undelta d strDP 1)

  -- Debug stuff
  -- pp <- getPosP
  -- debugM $ "printString: (p,pp,str)" ++ show (p,pp,str)
  -- Debug end

  --
  if not layout && c == 0
    then lift (epWhitespacePrint str) >>= \s -> tell EPWriter { output = s}
    else lift (epTokenPrint      str) >>= \s -> tell EPWriter { output = s}

--------------------------------------------------------

printStringAdvance :: (Monad m, Monoid w) => String -> EP w m ()
printStringAdvance str = do
  ss <- getAnchorU
  _ <- printStringAtRs ss str
  return ()

--------------------------------------------------------

newLine :: (Monad m, Monoid w) => EP w m ()
newLine = do
    (l,_) <- getPosP
    (ld,_) <- getPriorEndD
    printString False "\n"
    setPosP (l+1,1)
    setPriorEndNoLayoutD (ld+1,1)

padUntil :: (Monad m, Monoid w) => Pos -> EP w m ()
padUntil (l,c) = do
    (l1,c1) <- getPosP
    if | l1 == l && c1 <= c -> printString False $ replicate (c - c1) ' '
       | l1 < l             -> newLine >> padUntil (l,c)
       | otherwise          -> return ()

printWhitespace :: (Monad m, Monoid w) => Pos -> EP w m ()
printWhitespace = padUntil

printCommentAt :: (Monad m, Monoid w) => Pos -> String -> EP w m ()
printCommentAt p str = do
  debugM $ "printCommentAt: (pos,str)" ++ show (p,str)
  printWhitespace p >> printString False str

printStringAt :: (Monad m, Monoid w) => Pos -> String -> EP w m ()
printStringAt p str = printWhitespace p >> printString True str
