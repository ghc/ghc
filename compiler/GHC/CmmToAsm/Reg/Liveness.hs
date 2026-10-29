{-# LANGUAGE TypeFamilies #-}

-----------------------------------------------------------------------------
--
-- The register liveness determinator
--
-- (c) The University of Glasgow 2004-2013
--
-----------------------------------------------------------------------------

module GHC.CmmToAsm.Reg.Liveness (
        RegMap, emptyRegMap,
        BlockMap,
        LiveCmmDecl,
        InstrSR   (..),
        LiveInstr (..),
        unannotated,
        liveBorn,
        liveDieRead,
        liveDieWrite,
        LiveInfo (..),
        LiveBasicBlock,
        Regs,

        mapBlockTopM,
        mapGenBlockTopM,
        mapLiveCmmDecl, pprLiveCmmDecl,
        stripLive,
        stripLiveBlock,
        liveSets,
        slurpReloadCoalesce,
        patchEraseLive,
        regLiveness,
        cmmTopLiveness

  ) where
import GHC.Prelude

import GHC.Platform.Reg
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Format
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Utils

import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Label
import GHC.Cmm

import GHC.Data.Graph.Directed
import GHC.Data.OrdList
import GHC.Utils.Monad
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Platform
import GHC.Types.Unique (Uniquable(..))
import GHC.Types.Unique.Set
import GHC.Types.Unique.FM
import GHC.Data.Bag
import GHC.Utils.Monad.StrictState

import Data.List (sortOn, (\\))
import Data.Maybe
import Data.IntSet              (IntSet)
import GHC.Utils.Misc

-----------------------------------------------------------------------------

-- | Map from some kind of register to a.
type RegMap a = UniqFM Reg a

emptyRegMap :: RegMap a
emptyRegMap = emptyUFM

type BlockMap a = LabelMap a

-- | A set of live registers. It says nothing of their formats: every write ends
-- the liveness of a register's old value, so an instruction that keeps a part
-- of that value for later must list the register as read too. See (RF1) in Note
-- [Allocated register formats] in GHC.CmmToAsm.Reg.Linear.
type Regs = UniqSet Reg

addRegs, delRegs :: Regs -> [RegWithFormat] -> Regs
addRegs = foldl' (\ rs (RegWithFormat r _) -> addOneToUniqSet rs r)
delRegs = foldl' (\ rs (RegWithFormat r _) -> delOneFromUniqSet rs r)

type SlotMap a = UniqFM Slot a

type Slot = Int

-- | A top level thing which carries liveness information.
type LiveCmmDecl statics instr
        = GenCmmDecl
                statics
                LiveInfo
                [SCC (LiveBasicBlock instr)]


-- | The graph allocator also wants to use SPILL/RELOAD meta instructions,
--   so we'll keep those here.
data InstrSR instr
        -- | A real machine instruction
        = Instr  !instr

        -- | spill this reg to a stack slot
        | SPILL  !RegWithFormat !Int

        -- | reload this reg from a stack slot
        | RELOAD !Int !RegWithFormat

        deriving (Functor)

instance Instruction instr => Instruction (InstrSR instr) where
        regUsageOfInstr platform i
         = case i of
                Instr  instr  -> regUsageOfInstr platform instr
                SPILL  reg _  -> RU [reg] []
                RELOAD _ reg  -> RU [] [reg]

        patchRegsOfInstr i f
         = case i of
                Instr instr     -> Instr (patchRegsOfInstr instr f)
                SPILL  reg slot -> SPILL (updReg f reg) slot
                RELOAD slot reg -> RELOAD slot (updReg f reg)
          where
            updReg g (RegWithFormat reg fmt) = RegWithFormat (g reg) fmt

        isJumpishInstr :: Instruction instr => InstrSR instr -> Bool
        isJumpishInstr i
         = case i of
                Instr instr     -> isJumpishInstr instr
                _               -> False

        canFallthroughTo i bid
         = case i of
                Instr instr     -> canFallthroughTo instr bid
                _               -> False

        jumpDestsOfInstr i
         = case i of
                Instr instr     -> jumpDestsOfInstr instr
                _               -> []

        patchJumpInstr i f
         = case i of
                Instr instr     -> Instr (patchJumpInstr instr f)
                _               -> i

        mkSpillInstr            = error "mkSpillInstr[InstrSR]: Not making SPILL meta-instr"
        mkLoadInstr             = error "mkLoadInstr[InstrSR]: Not making LOAD meta-instr"

        takeDeltaInstr i
         = case i of
                Instr instr     -> takeDeltaInstr instr
                _               -> Nothing

        isMetaInstr i
         = case i of
                Instr instr     -> isMetaInstr instr
                _               -> False

        mkRegRegMoveInstr platform fmt r1 r2
            = Instr (mkRegRegMoveInstr platform fmt r1 r2)

        takeRegRegMoveInstr i
         = case i of
                Instr instr     -> takeRegRegMoveInstr instr
                _               -> Nothing

        mkJumpInstr target      = map Instr (mkJumpInstr target)

        mkStackAllocInstr platform amount =
             Instr <$> mkStackAllocInstr platform amount

        mkStackDeallocInstr platform amount =
             Instr <$> mkStackDeallocInstr platform amount

        pprInstr platform i = ppr (fmap (pprInstr platform) i)

        mkComment               = fmap Instr . mkComment


-- | An instruction with liveness information.
data LiveInstr instr
        = LiveInstr
        { liveInstr     :: !instr
        , liveUsage     :: !RegUsage -- ^ what 'regUsageOfInstr' gives for this instruction,
                                     --   'noUsage' for a meta instruction and for one that is 'unannotated'.
        , liveAfter     :: !Regs     -- ^ the registers live on entry to the block's next instruction;
                                     --   after a jump, not those that only its targets need.
        }
        deriving (Functor)

-- | An instruction that the graph allocator changed or added, for which
--   no liveness was computed since: 'regLiveness' does that after a spill.
unannotated :: instr -> LiveInstr instr
unannotated instr
        = LiveInstr instr noUsage emptyUniqSet

-- | Registers born in this instruction (written and not read).
liveBorn :: LiveInstr instr -> Regs
liveBorn LiveInstr { liveUsage = RU read written }
        = addRegs emptyUniqSet written `delRegs` read

-- | Registers that died because the block read them for the last time; a jump's
--   targets may still need them. One that only the targets need is not among
--   them: the linear allocator adds it (raInsn).
liveDieRead :: LiveInstr instr -> Regs
liveDieRead LiveInstr { liveUsage = RU read written, liveAfter = after }
        = mkUniqSet [ r | RegWithFormat r _ <- read
                        , not $ any (\ w -> getUnique w == getUnique r) written
                        , not $ r `elementOfUniqSet` after ]

-- | Registers that died because they were clobbered by something.
liveDieWrite :: LiveInstr instr -> Regs
liveDieWrite LiveInstr { liveUsage = RU _ written, liveAfter = after }
        = mkUniqSet [ r | RegWithFormat r _ <- written
                        , not $ r `elementOfUniqSet` after ]


-- | Stash regs live on entry to each basic block in the info part of the cmm code.
data LiveInfo
        = LiveInfo
        { li_statics :: LabelMap RawCmmStatics -- ^ cmm info table static stuff
        , li_entries :: [BlockId]              -- ^ entry points (first one is the
                                               --   entry point for the proc; none
                                               --   where the proc has no blocks).
        , li_regs    :: BlockMap Regs          -- ^ registers live on entry to this block, virtual and real
        , li_slots   :: BlockMap IntSet        -- ^ stack slots live on entry to this block
        , li_targets :: BlockMap [BlockId]     -- ^ each block's jump targets
        }


-- | A basic block with liveness information.
type LiveBasicBlock instr
        = GenBasicBlock (LiveInstr instr)


instance Outputable instr
      => Outputable (InstrSR instr) where

        ppr (Instr realInstr)
           = ppr realInstr

        ppr (SPILL (RegWithFormat reg _fmt) slot)
           = hcat [
                text "\tSPILL",
                char ' ',
                ppr reg,
                comma,
                text "SLOT" <> parens (int slot)]

        ppr (RELOAD slot (RegWithFormat reg _fmt))
           = hcat [
                text "\tRELOAD",
                char ' ',
                text "SLOT" <> parens (int slot),
                comma,
                ppr reg]

instance OutputableP env instr => OutputableP env (InstrSR instr) where
   pdoc env i = ppr (fmap (pdoc env) i)

instance Outputable instr
      => Outputable (LiveInstr instr) where

        ppr li
         =  ppr (liveInstr li)
                $$ (nest 8
                        $ vcat
                        [ pprRegs (text "# born:    ") (liveBorn li)
                        , pprRegs (text "# r_dying: ") (liveDieRead li)
                        , pprRegs (text "# w_dying: ") (liveDieWrite li) ]
                    $+$ space)

         where  pprRegs :: SDoc -> Regs -> SDoc
                pprRegs name regs
                 | isEmptyUniqSet regs  = empty
                 | otherwise            = name <>
                     (pprUFM (getUniqSet regs) (hcat . punctuate space . map ppr))

instance OutputableP env instr => OutputableP env (LiveInstr instr) where
   pdoc env i = ppr (fmap (pdoc env) i)

instance OutputableP Platform LiveInfo where
    pdoc env info
        =  (pdoc env (li_statics info))
        $$ text "# entryIds         = " <> ppr (li_entries info)
        $$ text "# liveVRegsOnEntry = " <> ppr (li_regs info)
        $$ text "# liveSlotsOnEntry = " <> ppr (li_slots info)




-- | map a function across all the basic blocks in this code (monadic version)
--
mapBlockTopM
        :: Monad m
        => (LiveBasicBlock instr -> m (LiveBasicBlock instr))
        -> LiveCmmDecl statics instr -> m (LiveCmmDecl statics instr)

mapBlockTopM _ cmm@(CmmData{})
        = return cmm

mapBlockTopM f (CmmProc header label live sccs)
 = do   sccs'   <- mapM (mapM f) sccs
        return  $ CmmProc header label live sccs'


-- | map a function across all the basic blocks in this code (monadic version)
mapGenBlockTopM
        :: Monad m
        => (GenBasicBlock            i  -> m (GenBasicBlock            i))
        -> (GenCmmDecl d h (ListGraph i) -> m (GenCmmDecl d h (ListGraph i)))

mapGenBlockTopM _ cmm@(CmmData{})
        = return cmm

mapGenBlockTopM f (CmmProc header label live (ListGraph blocks))
 = do   blocks' <- mapM f blocks
        return  $ CmmProc header label live (ListGraph blocks')


-- | The sets of registers in conflict: those live on entry to a block and, for
--   each of its instructions, those live after it or written by it. One written
--   and never read, likely a result that is not used, needs a hreg too. Those
--   that only a jump's targets need are in the set before the jump.
liveSets :: Instruction instr => [LiveCmmDecl statics instr] -> [Regs]
liveSets code
        = [ rs
          | CmmProc info _ _ sccs <- code
          , BasicBlock blockId instrs <- flattenSCCs sccs
          , rs <- mapFindWithDefault (panic "liveSets: bad block")
                                     blockId (li_regs info)
                  : [ liveAfter li `addRegs` writes (liveUsage li)
                    | li <- instrs, not $ isMetaInstr $ liveInstr li ] ]


-- | For spill\/reloads
--
--   SPILL  v1, slot1
--   ...
--   RELOAD slot1, v2
--
--   If we can arrange that v1 and v2 are allocated to the same hreg it's more likely
--   the spill\/reload instrs can be cleaned and replaced by a nop reg-reg move.
--
--
slurpReloadCoalesce
        :: forall statics instr. Instruction instr
        => LiveCmmDecl statics (InstrSR instr)
        -> Bag (Reg, Reg)

slurpReloadCoalesce live
        = slurpCmm emptyBag live

 where
        slurpCmm :: Bag (Reg, Reg)
                 -> GenCmmDecl t t1 [SCC (LiveBasicBlock (InstrSR instr))]
                 -> Bag (Reg, Reg)
        slurpCmm cs CmmData{}   = cs
        slurpCmm cs (CmmProc _ _ _ sccs)
                = slurpComp cs (flattenSCCs sccs)

        slurpComp :: Bag (Reg, Reg)
                     -> [LiveBasicBlock (InstrSR instr)]
                     -> Bag (Reg, Reg)
        slurpComp  cs blocks
         = let  (moveBags, _)   = runState (slurpCompM blocks) emptyUFM
           in   unionManyBags (cs : moveBags)

        slurpCompM :: [LiveBasicBlock (InstrSR instr)]
                   -> State (UniqFM BlockId [UniqFM Slot Reg]) [Bag (Reg, Reg)]
        slurpCompM blocks
         = do   -- run the analysis once to record the mapping across jumps.
                mapM_   (slurpBlock False) blocks

                -- run it a second time while using the information from the last pass.
                --      We /could/ run this many more times to deal with graphical control
                --      flow and propagating info across multiple jumps, but it's probably
                --      not worth the trouble.
                mapM    (slurpBlock True) blocks

        slurpBlock :: Bool -> LiveBasicBlock (InstrSR instr)
                   -> State (UniqFM BlockId [UniqFM Slot Reg]) (Bag (Reg, Reg))
        slurpBlock propagate (BasicBlock blockId instrs)
         = do   -- grab the slot map for entry to this block
                slotMap         <- if propagate
                                        then getSlotMap blockId
                                        else return emptyUFM

                (_, mMoves)     <- mapAccumLM slurpLI slotMap instrs
                return $ listToBag $ catMaybes mMoves

        slurpLI :: SlotMap Reg                           -- current slotMap
                -> LiveInstr (InstrSR instr)
                -> State (UniqFM BlockId [SlotMap Reg])  -- blockId -> [slot -> reg]
                                                        --      for tracking slotMaps across jumps

                         ( SlotMap Reg           -- new slotMap
                         , Maybe (Reg, Reg))            -- maybe a new coalesce edge

        slurpLI slotMap li

                -- remember what reg was stored into the slot
                | SPILL (RegWithFormat reg _fmt) slot  <- liveInstr li
                , slotMap'                             <- addToUFM slotMap slot reg
                = return (slotMap', Nothing)

                -- add an edge between the this reg and the last one stored into the slot
                | RELOAD slot (RegWithFormat reg _fmt) <- liveInstr li
                = case lookupUFM slotMap slot of
                        Just reg2
                         | reg /= reg2  -> return (slotMap, Just (reg, reg2))
                         | otherwise    -> return (slotMap, Nothing)

                        Nothing         -> return (slotMap, Nothing)

                -- if we hit a jump, remember the current slotMap
                | targets       <- jumpDestsOfInstr (liveInstr li)
                , not $ null targets
                = do    mapM_   (accSlotMap slotMap) targets
                        return  (slotMap, Nothing)

                | otherwise
                = return (slotMap, Nothing)

        -- record a slotmap for an in edge to this block
        accSlotMap slotMap blockId
                = modify (\s -> addToUFM_C (++) s blockId [slotMap])

        -- work out the slot map on entry to this block
        --      if we have slot maps for multiple in-edges then we need to merge them.
        getSlotMap blockId
         = do   map             <- get
                let slotMaps    = fromMaybe [] (lookupUFM map blockId)
                return          $ foldr mergeSlotMaps emptyUFM slotMaps

        mergeSlotMaps :: SlotMap Reg -> SlotMap Reg -> SlotMap Reg
        mergeSlotMaps map1 map2
                -- toList sadly means we have to use the _Directly style
                -- functions.
                -- TODO: We shouldn't need to go through a list here.
                = listToUFM_Directly
                $ [ (k, r1)
                  | (k, r1) <- nonDetUFMToList map1
                  -- This is non-deterministic but we do not
                  -- currently support deterministic code-generation.
                  -- See Note [Unique Determinism and code generation]
                  , case lookupUFM_Directly map2 k of
                          Nothing -> False
                          Just r2 -> r1 == r2 ]


-- | Strip away liveness information, yielding NatCmmDecl
stripLive
        :: Instruction instr
        => NCGConfig
        -> LiveCmmDecl statics (InstrSR instr)
        -> NatCmmDecl statics instr

stripLive _ (CmmData sec ds)
        = CmmData sec ds
stripLive config (CmmProc info label live sccs)
        = CmmProc (li_statics info) label live $ ListGraph $ map (stripLiveBlock config) $
                -- the later passes take the entry point from the front
                sortOn (\b -> blockId b /= head (li_entries info)) $ flattenSCCs sccs


-- | Pretty-print a `LiveCmmDecl`
pprLiveCmmDecl :: (OutputableP Platform statics, Instruction instr) => Platform -> LiveCmmDecl statics instr -> SDoc
pprLiveCmmDecl platform d = pdoc platform (mapLiveCmmDecl (pprInstr platform) d)


-- | Map over instruction type in `LiveCmmDecl`
mapLiveCmmDecl
   :: (instr -> b)
   -> LiveCmmDecl statics instr
   -> LiveCmmDecl statics b
mapLiveCmmDecl f proc = fmap (fmap (fmap (fmap (fmap f)))) proc

-- | Strip away liveness information from a basic block,
--   and make real spill instructions out of SPILL, RELOAD pseudos along the way.

stripLiveBlock
        :: Instruction instr
        => NCGConfig
        -> LiveBasicBlock (InstrSR instr)
        -> NatBasicBlock instr

stripLiveBlock config (BasicBlock i lis)
 =      BasicBlock i instrs'

 where  (instrs', _)
                = runState (spillNat nilOL lis) 0

        spillNat :: Instruction instr => OrdList instr -> [LiveInstr (InstrSR instr)] -> State Int [instr]
        spillNat acc []
         =      return (fromOL acc)

        spillNat acc (LiveInstr { liveInstr = SPILL reg slot } : instrs)
         = do   delta   <- get
                spillNat (acc `appOL` toOL (mkSpillInstr config reg delta slot)) instrs

        spillNat acc (LiveInstr { liveInstr = RELOAD slot reg } : instrs)
         = do   delta   <- get
                spillNat (acc `appOL` toOL (mkLoadInstr config reg delta slot)) instrs

        spillNat acc (LiveInstr { liveInstr = Instr instr } : instrs)
         | Just i <- takeDeltaInstr instr
         = do   put i
                spillNat acc instrs
         | otherwise
         =      spillNat (acc `snocOL` instr) instrs


-- | Patch the registers in this code according to this register mapping.
--   also erase reg -> reg moves when the reg is the same.
--   also erase reg -> reg moves when the destination dies in this instr.
--   The liveness of the instructions goes, as it names the old registers.
patchEraseLive
        :: (Instruction instr, HasDebugCallStack)
        => (Reg -> Reg)
        -> LiveCmmDecl statics instr -> LiveCmmDecl statics instr

patchEraseLive patchF cmm
        = patchCmm cmm
 where
        patchCmm cmm@CmmData{}  = cmm

        patchCmm (CmmProc info label live sccs)
         = let  -- See Note [Unique Determinism and code generation]
                regs = mapMap (mapUniqSet patchF) (li_regs info)
           in   CmmProc info { li_regs = regs } label live $
                map (fmap patchBlock) sccs

        patchBlock (BasicBlock id lis)
                = BasicBlock id $ patchInstrs lis

        patchInstrs []          = []
        patchInstrs (li : lis)

                | Just (r1, r2) <- takeRegRegMoveInstr (liveInstr li)
                , patchF r1 == patchF r2 || r2 `elementOfUniqSet` liveDieWrite li
                = patchInstrs lis

                | otherwise
                = unannotated (patchRegsOfInstr (liveInstr li) patchF)
                : patchInstrs lis

--------------------------------------------------------------------------------
-- | Convert a NatCmmDecl to a LiveCmmDecl, with liveness information

cmmTopLiveness
        :: Instruction instr
        => Platform
        -> NatCmmDecl statics instr
        -> LiveCmmDecl statics instr
cmmTopLiveness _ (CmmData i d)
        = CmmData i d

cmmTopLiveness platform proc@(CmmProc info lbl live (ListGraph blocks))
        = CmmProc (LiveInfo info entries block_live mapEmpty targets)
                lbl live live_sccs
   where
        (block_live, live_sccs)
                        = livenessSCCs platform
                        $ reverse  -- each SCC came after those it jumps to
                        $ stronglyConnCompFromEdgedVerticesUniqR nodes
        nodes           = [ DigraphNode block id
                              (concatMap jumpDestsOfInstr instrs)
                          | block@(BasicBlock id instrs) <- blocks ]
        targets         = mapFromList
                          [ (b, ds) | DigraphNode _ b ds <- nodes ]

        first           = map blockId (take 1 blocks)
        entries         = first ++ (entryBlocks proc \\ first)

--------------------------------------------------------------------------------
-- Annotate code with register liveness information
--

-- | Annotate code again that the graph allocator changed.
regLiveness
        :: Instruction instr
        => Platform
        -> LiveCmmDecl statics instr
        -> LiveCmmDecl statics instr

regLiveness _ (CmmData i d)
        = CmmData i d

regLiveness platform (CmmProc info lbl live sccs)
        = CmmProc info { li_regs = block_live } lbl live live_sccs
   where
        (block_live, live_sccs) = livenessSCCs platform
                                $ map (fmap (node . fmap liveInstr)) sccs
        node block@(BasicBlock i _)
                = DigraphNode block i (mapFindWithDefault [] i (li_targets info))

-- | Annotate the blocks of SCCs, given each before those it jumps to, and return
--   the registers live on entry to each block with them.
livenessSCCs
        :: Instruction instr
        => Platform
        -> [SCC (Node BlockId (NatBasicBlock instr))]
        -> (BlockMap Regs, [SCC (LiveBasicBlock instr)])

livenessSCCs platform = foldr walk (mapEmpty, [])
 where
        -- a block jumps only to blocks of its own SCC and of later ones
        walk scc (!blockmap, done) = (: done) <$> case scc of
          AcyclicSCC node  -> AcyclicSCC
                <$> livenessBlock platform blockmap (node_payload node)
          CyclicSCC  nodes -> CyclicSCC <$> livenessCyclic platform blockmap nodes


-- | Annotate the blocks of a cyclic SCC with register liveness information,
--   walking a block again where the registers live on entry to a block it jumps
--   to have changed since.
livenessCyclic
       :: Instruction instr
       => Platform
       -> BlockMap Regs
       -> [Node BlockId (NatBasicBlock instr)]
       -> (BlockMap Regs, [LiveBasicBlock instr])

livenessCyclic platform blockmap nodes
   -- livenessBlock looks up blocks of the SCC in the first walk already
 = go ( foldl' (\m n -> mapInsert (node_key n) emptyUniqSet m) blockmap nodes
      , mapEmpty, setEmpty )
 where
        -- A round visits all blocks, from the last to the first; the rounds end
        -- as the registers live on entry only grow. grown: the blocks for which
        -- they grew at the last visit.
        go st
         | setNull grown = (bm, mapMaybe (\n -> mapLookup (node_key n) out) nodes)
         | otherwise     = go st'
         where st'@(bm, out, grown) = foldr visit st order

        -- Between two visits to a block each other one is visited once, so that
        -- grown has those of its targets that grew since its last visit.
        visit (DigraphNode block i dests) (!bm, !out, !grown)
         | i `mapMember` out, not (any (`setMember` grown) dests)
         = (bm, out, setDelete i grown)
         | otherwise
         = ( bm', mapInsert i block' out
           , if mapLookup i bm == mapLookup i bm' then setDelete i grown
                                                  else setInsert i grown )
         where (bm', block') = livenessBlock platform bm block

        -- The blocks in reverse postorder: each comes before those it jumps
        -- to, but for the jumps back that make the loops.
        order = topologicalSortG $ graphFromEdgedVerticesUniq nodes


-- | Annotate a basic block with register liveness information.
--
livenessBlock
        :: Instruction instr
        => Platform
        -> BlockMap Regs
        -> NatBasicBlock instr
        -> (BlockMap Regs, LiveBasicBlock instr)

livenessBlock platform blockmap (BasicBlock block_id instrs)
 = (blockmap', BasicBlock block_id instrs')
 where
        !(!regsLiveOnEntry, instrs') = back instrs
        !blockmap'          = mapInsert block_id regsLiveOnEntry blockmap

        back []             = (emptyUniqSet, [])
        back (instr : rest)
         = let !(!after, rest') = back rest
               -- on some targets regUsageOfInstr panics on a meta instruction
               !usage@(RU read written)
                 | isMetaInstr instr = noUsage
                 | otherwise         = regUsageOfInstr platform instr
               !before = foldl' unionUniqSets
                                ((after `delRegs` written) `addRegs` read)
                                (map liveInto (jumpDestsOfInstr instr))
           in  (before, LiveInstr instr usage after : rest')

        -- A target is missing where the SCCs are out of order.
        liveInto target
         = fromMaybe (pprPanic "livenessBlock: unknown target" (ppr target))
                     (mapLookup target blockmap)
