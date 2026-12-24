{-# LANGUAGE CPP #-}

{-
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}



-- | The @GHC.Builtin@ interface to the compiler's prelude knowledge.
--
-- This module serves as the central gathering point for names which the
-- compiler knows something about. This includes functions for,
--
--  * discerning whether a 'Name' is known-key
--
--  * given a 'Unique', looking up its corresponding known-key 'Name'
--
-- See Note [Overview of known entities]
-- and Note [Overview of wired-in things] for information
-- about the types of "known" things in GHC.

module GHC.Builtin (
        -- * Main exports
        wiredInNames, wiredInIds, ghcPrimIds,
        knownKeyTable, knownKeyOccMap, knownKeyUniqMap,
        knownKeyOccName, knownKeyOccName_maybe,

        -- * Known names
        wiredInNamesMap, lookupKnownNameInfo,

        -- * Random other things
        maybeCharLikeCon, maybeIntLikeCon,
        allNameStrings, allNameStringList,
        itName, mkUnboundName, isUnboundName,

        -- * Class categories
        isNumericClass, isStandardClass,
        numericClassKeys, fractionalClassKeys, standardClassKeys,
        derivableClassKeys, interactiveClassKeys

    ) where

import GHC.Prelude


import GHC.Builtin.PrimOps
import GHC.Builtin.PrimOps.Ids
import GHC.Builtin.WiredIn.Types
import GHC.Builtin.WiredIn.Types.Box ( boxWiredInTyCons )
import GHC.Builtin.WiredIn.TypeLits ( typeNatTyCons, typeNatCoAxiomRulesList )
import GHC.Builtin.WiredIn.Ids ( wiredInIds, ghcPrimIds )
import GHC.Builtin.WiredIn.Prim
import GHC.Builtin.KnownKeys

import GHC.Core.Class
import GHC.Core.ConLike ( ConLike(..) )
import GHC.Core.DataCon
import GHC.Core.Multiplicity ( Scaled(..) )
import GHC.Core.TyCon

import GHC.Types.Id
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.RepType ( typePrimRep )
import GHC.Types.SrcLoc
import GHC.Types.TyThing
import GHC.Types.Unique
import GHC.Types.Unique.FM

import GHC.Utils.Outputable
import GHC.Utils.Misc as Utils
import GHC.Utils.Panic
import GHC.Utils.Constants (debugIsOn)

import GHC.Data.List.SetOps
import GHC.Data.FastString
import qualified GHC.Data.List.Infinite as Inf

import qualified Data.List.NonEmpty as NE


{- *********************************************************************
*                                                                      *
                     Known-occ things
*                                                                      *
********************************************************************* -}

{- Note [Overview of known entities]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
There are three kinds "known entities", that is, entities that GHC knows
something about.  The three kinds are
  * known-occ entities
  * known-key entities
  * wired-in entities
A "known entity" has a "known name".

There is a spectrum here:
  - It is easy, cheap, and robust to add a new known-occ entity; but
    GHC does not know much about it.
  - In contrast, it is expensive and relatively fragile to add a new
    wired-in entity; but in exchange GHC knows a lot about it.
  - Known-key entities are in the middle.
Use the cheapest one that does what you need!

Here are more details.

A "wired-in" entity:
  * Defined in GHC.Builtin.WiredIn.*
  * GHC knows its Unique, OccName
  * GHC knows its defining module
  * GHC knows its data constructors etc
  So GHC knows /everything/ about it.  See Note [Overview of wired-in things].

  We try hard to avoid wired-in things; it's tricky to ensure that GHC's static
  knowledge precisely reflects the code in the library.

A "known-key" entity:
  * Defined in GHC.Builtin.KnownKeys
  * Its Unique and OccName are baked into GHC. Its Unique is called a KnownKey.
  * It is exported by GHC.Essentials
  * But that's all that GHC knows about it
  In particular, GHC does /not/ know in which module the entity is defined.

  Example: the `Eq` class has OccName "Eq" and unique `eqClassKey`.  It happens
  to be defined in ghc-internal:GHC.Internal.Classes, but GHC does not know that.

  Every known-key entity is also a known-occ entity, but not vice versa.

  See Note [Recipe for adding a known-key name] for how to add a known-key name
  to GHC. It's not hard.

A "known-occ" entity:
  * Defined in GHC.Builtin.KnownOccs
  * Its OccName is baked into GHC -- we call it a KnownOcc
  * It is exported by GHC.Essentials
  * But that's all that GHC knows about it
  In particular, GHC does /not/ know in which module the entity is defined,
  nor its Unique.

  Example: GHC.Internal.TH.Lib.varE is a known-occ name.  GHC knows its OccName,
  namely "varE", but that is all.

  It is significantly easier to add a known-occ entity to GHC than a known-key
  entity, so we use known-occ entities whenever we can.

  Every known-key entity is also a known-occ entity, but not vice versa.

When do we use each of these?

* WIRED-IN.  We use a wired-in entity when we want a statically-defined Type or TyCon.
  E.g. `boolTy` uses the wired-in TyCon `boolTyCon`.  We want a static `boolTy` so
  we can use it in `mkIfThenElse`, which is a pure function with no monad in sight.

* KNOWN-KEY. We use a known-key entity when we want a fast test to say, for example,
  "are you /the/ Typeable class?", not some other class that happens to be called
  "Typeable".  It checks this using
       cls `hasKnownKey` typeableClassKey
  or equivalently
       getUnique cls == typeableClassKey
  where GHC.Builtin.KnownKeys.typeableClassKey is the statically chosen unique
  for `Typeable`.  See `GHC.Tc.Instance.Class.matchGlobalInst`

  Very similarly, see `GHC.Tc.Deriv.Utils.stockSideConditions`, which checks if a
  class is suitable for stock deriving.

  * For type-class defauting GHC has built-in defaulting behaviour
    for Num, IsString, etc.   It gets hold of these classes via their known key, via
       tcLookupKnownKeyClass :: KnownKey -> TcM Class
    See GHC.Tc.Gen.Default.tcDefaultDecls.

* KNOWN_OCC. We use a known-occ entity when we just want to /refer/ to the thing in,
  say, the code generated for a `deriving` clause.  Here is why GHC might want to
  refer to a known-occ entity:

  * When desugaring a Template Haskell quotation, in GHC.HsToCore.Quote, GHC
    must generate Core that mentions a myriad of functions defined in
    ghc-internal:GHC.Internal.TH.Lib, such as `varE`, `conE`, `funD`, etc etc.
    They don't need a fixed /unique/, but we still need to find them, so we use
    their /OccName/.  They are "known-occ" entities.

    To do the lookup it uses
       dsLookupKnownOccId :: KnownOcc -> DsM TyThing

  * When dealing with `deriving` clauses, GHC generates (LHsBinds GhcPs) bindings,
    and then renames and typechecks them.  These bindings refer to a myriad of
    identifiers, such as `(==)`, `(>)`, `inRange`, and so on.  Again GHC does not
    need to know a statically-known unique for them, but it does need to find them
    so it uses known-occ names for them.  See lots and lots of definitions like
       gunfold_RDR :: RdrName
       gunfold_RDR     = knownVarOccRdrName  "gunfold"
   in GHC.Builtin.KnownOccs.  This definition constructs a known-occ RdrName; sse
       knownOccRdrName :: KnownOcc -> RdrName
   in GHC.Types.Name.Reader

  * When desugaring, the desugarer wants to refer to a particular
    class, type, or function.  It does this via (e.g.)
       dsLookupKnownOccTyCon eitherTyConOcc
    where
       dsLookupKnownOccTyCon :: KnownOcc -> DsM TyCon

    For known-key entities you can also use
       dsLookupKnownKeyTyCon :: KnownKey -> DsM TyCon
    by giving it the known key of the entity.

To implement all this, here are the moving parts.

---------------------------
How known-occ entities work
---------------------------

* INVARIANT (KnownOccNameInvariant): It is a requirement that all known-occ
  entities have distinct OccNames. We could have multiple name-spaces, but in practice
  this is not an onerous restriction.  But see Note [Tricky known-occ cases] in
  GHC.Builtin.KnownOccs for some awkward cases.

* A distinguished module `GHC.Essentials` exports all the known-key and known-occ
  entities names. There is nothing special about this module except that GHC knows its
  name and can import it.

  In effect, the `mi_exports` of `GHC/Essentials.hi` tells GHC where each
  known-occ name is defined.  It is /the/ place where we define canonically which
  particular "Eq" you mean when you want the known-occ "Eq".

  This is a big reason for (KnownOccNameInvariant): an export list cannot have two
  entities with the same OccName.

  See Note [Finding GHC.Essentials] for how GHC finds the GHC.Essentials module.

* There are three flags that control the treatment of known entities:
    -frebindable-known-names
    -fdefines-known-key-names
    -fexclude-known-key-define=wombat   See wrinkle (KN2)
  Details in the following bullets.

* You initiate a known-occ lookup by calling
       tcLookupKnownOccTyCon :: KnownOcc -> TcM TyCon
       dsLookupKnownOccTyCon :: KnownOcc -> DsM TyCon

  The first thing we do is to get the `KnownEntitySource`, via `getKnownKeySource`.
  There are then two cases, covered in the following sections.

* Known-occ lookup (normal case: KES_FromModule)
  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  In normal client code, suppose the desugarer calls
     dsLookupKnownKeyTyCon ioTyConKey
  or
     dsLookupKnownOccTyCon rationalTyConOcc

  Then, in `GHC.Iface.Load.loadKnownKeyOccMaps` (called once per module compilation):

    * GHC finds the GHC.Essentials module this module implicitly imports, and
      loads its interface. See Note [Finding GHC.Essentials].

    * It uses the interface's `mi_exports` to build `KnownKeyNameMaps`,
      which has (a) a map from the KnownKey of each known-key entity to its Name
                (b) a map from the KnownOcc of each known-occ entity to its Name

  Now it can simply look up `rationalTyConKey` in those maps. Easy!
  See `GHC.Iface.Load.lookupKnownKeyThing` and `lookupKnownOccThing`.

* Known-occ lookup (base case: KES_InScope)
  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  We can't follow the above plan when compiling modules in `base` or `ghc-internal` because
  GHC.Essentials has not yet been compiled!  Instead, we use (roughly) whatever is in
  scope with the desired `OccName`, rather like `-XRebindableSyntax`.

  More precisely, when compiling modules in `ghc-internal` or `base`:

    * We switch on -frebindable-known-names

    * That ensures that we pass `KES_InScope gbl_rdr_env` to `lookupKnownKeyThing`

    * Suppose we are looking up the known-occ entity "wombat".   The key function is
      `lookupKnownGRE`:
         * First we look in the `gbl_rdr_env` for the /qualified/ name `Rebindable.wombat`.
           If we find a unique hit, choose it.
         * Otherwise we look in `gbl_rdr_env` for the /unqualified/ name `wombat`.
           If we find a unique hit, choose it.

      This plan means that we can have an unrelated local binding for `wombat` and still
      not get confused provided we import Rebindable.wombat.

  This does mean that in `base` and `ghc-internal` we need quite a few extra imports that
  look like    import GHC.InternalNum as Rebindable
          or   import qualified GHC.Internal.Num as Rebindable
  See also wrinkle (KN1)


---------------------------
How known-key entities work
---------------------------
Known-key entities are

* Each known-key entity has a /statically-chosen/ unique, fixed in GHC.Builtin.KnownKeys.
  e.g. eqClassKey :: KnownKey
       eqClassKey = mkPreludeClassUnique 3

* All the known-key names are gathered in one table:
      knownKeyTable :: [(KnownOcc, KnownKey)]
      knownKeyTable
        = [ (mkTcOcc "IO", ioTyConKey)
          , (mkTcOcc "Eq", eqClassKey)
          ... etc ... ]

* Because of (KnownOccNameInvariant) we can turn that table into two mappings:

      knownKeyOccMap :: OccEnv KnownKey
      knownKeyOccMap = mkOccEnv knownKeyTable

      knownKeyUniqMap :: UniqFM KnownKey KnownOcc

* DEFINING.  In the module that /defines/ a known-key name, such as
      the `Num` class in ghc-internal:GHC.Internal.Num
  we must assign the correct Unique at its definitino site. So in
  `GHC.Rename.Env.newTopVanillaSrcBinder`, if -fdefines-known-key-names is set
  (Opt_DefinesKnownKeyNames), we check the OccName against the list in `knownKeyTable`;
  if it appears there, we use the Unique from the table.

* SERIALISING.
  - When we serialise a known-key name into an interface file, we mark it as such.
    See `serialise_one` in GHC.Iface.Binary.putSymbolTable.
  - When deserialising a name from an interface file, we check the known-key bit,
    If it is set, we get the Unique from the `knownKeyTable`,
    and use `mkKnownKeyName` rather than `mkExternalName` to build the Name.

Wrinkles

(KN1) An import declaration may look entirely unused, if it is there solely to
   bring a known-occ name into scope for the desugarer. Why?  Becuase we only generate
   usage information, to drive unused-import warnings, in the renamer and typechecker.
   Not, currently, the desugarer.

   So we simply suppress an unused-import-decl warning if it has a "as Rebindable"
   qualifier.  See (UI1) in Note [Unused imports] in GHC.Rename.Names

(KN2) The flag `-fdefines-known-key-names` is module-wide.  But what if that module
   happens to define an entity that /isn't/ a known-key entity, but /does/ share the
   same OccName.   For example:
          module GHC.Internal.Data.Foldable where
             class Foldable t where { ...; toList :: t a -> [a] }
          module GHC.Internal.IsList where
             class IsList l where { ...; toList :: l -> [Item l] }
   Foldable is a known-key entity, so GHC.Internal.Data.Foldable must be compiled
   with `-fdefines-known-key-names`.  But its `toList` method is /not/ known-key.
   Rather, the `toList` from GHC.Internal.IsList is the known-key entity.

   So we compile GHC.Internal.Data.Foldable with
       -fexclude-known-key-define=toList

(KN3) We don't need to export wired-in entities from GHC.Essentials
  because we (should) never look up a wired-in name via its key.  That is,
  `GHC.Iface.Load.lookupKnownKeyName` should never be called on the key of
  a wired-in name.

  However, it's not wrong for GHC.Essentials to export more than necessary.

  Alternative: export all wired-in entities from GHC.Essentials.  But that
  would simply bloat the interface for no good reason.

(KN4) In a KES_InScope record we keep, for the module being compiled
        ke_rdr_env      :: GlobalRdrEnv
        ke_gbl_type_env :: TypeEnv
        ke_lcl_type_env :: TcTypeEnv
   We need the latter two to support `tcLookupKnownOccId` and friends. We need both
   the global `TypeEnv` and the local `TcTypeEnv` because during typechecking we
   keeps types and classes in the global type envt, but `Id`s in the local type envt.
   (Ids move to the global type env during zonking; see `zonkTopDecls`.)


Note [Recipe for adding a known-occ name]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
To make `wombat` into a known-occ name, you do the following:

* Ensure that the module `GHC.Essentials` exports `wombat`.

* In any module in `base` or `ghc-internal` (which are compiled with
  -frebindable-known-names), in which `wombat` is needed, ensure
  that `wombat` is in scope by saying `import M( wombat )`, or
     import qualified M as Rebindable( wombat )

  Using the `as Rebindable` qualifier will suppress any unused-import-decl warnings.

  You do not need to import the precise module in which `wombat` is /defined/,
  although you may.  It is enough simply to bring `wombat` in scope by importing a
  module that re-exports it. You can even import `GHC.Essentials`, if doing so
  does not create a module loop!

Note [Recipe for adding a known-key name]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
To make `wombat` into a known-key name, do the following.

* Ensure that the module M that defines `wombat` is compiled with `-fdefines-known-key-names`.

* If M.hs has an `M.hs-boot` file, ensure that it too is compiled
  with `-fdefines-known-key-names`.

* Ensure that the module `GHC.Essentials` exports `wombat`.

* In GHC.Builtin.KnownKeys define a static unique
     wombatKey :: KnownKey
     wombatKey = mkPreludeMiscIdUnique 892
  with an unused unique, here 892.

* Add an entry
      (mkVarOcc "wombat", wombatKey)
  to the big list `GHC.Builtin.KnownKeys.knownKeyTable`

* Just like for known-occ names above, in any module in `base` or `ghc-internal` (which
  are compiled with -frebindable-known-names), ensure that `wombat` is
  in scope by saying `import M( wombat )`.

Note [Known entities and reinstallable base]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The design of known-entities in GHC, described in Note [Overview of known entities],
is carefully crafted to support a single version of GHC to compile different
versions of base, even though GHC itself is compiled against a fixed version of
`base` (e.g. GHC 10.0 against `base` 4.33).

Any compiler-internal machinery (such as wired-in entities) is confined to the
`ghc-internal` package, which is fixed for any GHC version. To support multiple
versions of `base`, `base` includes compatibility code that allows it to compile
against a range of versions of `ghc-internal`.

To avoid all known entities residing in `ghc-internal`, we allow `base` itself
to define known entities; GHC finds them by looking them up in `GHC.Essentials`
as described in Note [Overview of known entities].

Let's compare two examples: `coerce` and `enumFromTo`.

  coerce (wired-in)

    `coerce` is defined in `ghc-internal:GHC.Internal.Prim` and wired-in with a
    fixed unique (see `GHC.Builtin.WiredIn.Ids.coerce{Id,Name}`).
    It is re-exported by `base:Data.Coerce`.

    Suppose GHC-x compiles a module containing an occurrence of `Data.Coerce.coerce`.
    As `base` imports `coerce` from `ghc-internal-x` and re-exports it, GHC
    resolves `coerce` to the wired-in `Id` with its known unique.

  enumFromTo (known-occ)

    `enumFromTo` is a method of the `Enum` typeclass, exposed to users via `Prelude`.
    GHC records only its occurrence name (see `GHC.Builtin.KnownOccs.enumFromTo_RDR`)

    Suppose GHC-x needs to compile `[a..b]`. It needs to desugar this syntax to
    `enumFromTo a b`; to do this it loads the interface file of `GHC.Essentials`
    defined in the version of `base` we are compiling against, and looks up
    `enumFromTo` (see `GHC.Iface.Load.lookupKnownOccName`). This means GHC never
    needs to know where precisely `enumFromTo` is defined, allowing it to be
    defined anywhere (wherever in `base`, or in a module imported by `base`).

Note [Finding GHC.Essentials]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
As explained in Note [Overview of known entities], we insert implicit
dependencies on GHC.Essentials to resolve known entities. This dependency must
behave exactly like an ordinary dependency: contribute to the the module graph,
be recorded in the interface file, be re-checked for recompilation, and mark
the unit that provides it as used.

We achieve this by making it an ordinary dependency: GHC generates a real import
declaration for GHC.Essentials, in `GHC.Parser.Header.mkEssentialsImports`,
exactly as it generates one for Prelude. `GHC.Parser.Header.mkImplicitImports`
is the single source of truth for the implicit imports of a module, and is used
both when computing module graph edges and when renaming the import declarations.
Nothing downstream needs to know that GHC.Essentials is special: the module graph,
`ImportAvails`, `Dependencies`, `Usage` and recompilation checking all treat it
as the import that it is.

Only two bits of special logic are necessary:

  (Essentials1) The implicit GHC.Essentials import brings nothing into scope.

    We achieve this by setting the 'ImpuserList' to 'ImpUserDependOnly'. Two
    things follow in 'GHC.Rename.Names.rnImportDecl':

      - it contributes no `GlobalRdrEnv`, and

      - it registers in `imp_mods` as a /system/ import (`ImportedBySystem`),
        so every user-facing view of the module's imports -- name suggestions,
        `module M` re-exports, Safe Haskell's import checks, Template Haskell's
        `reifyModule` -- ignores it, as desired.

    It is nevertheless a "whole module" import, so the 'Usage' recorded for it
    is keyed on the whole export list of GHC.Essentials: any change to what
    GHC.Essentials exports triggers recompilation.

  (Essentials2) GHC.Essentials is allowed to be hidden in its unit.

    We don't want GHC.Essentials to be an exposed module in "base", as it's an
    implementation detail that we don't want to leak to users.

    Hiddenness only ever obstructs the resolution of a `ModuleName` into a
    `Module`. So every function that does that resolution takes a
    `ModuleLookupScope` saying whether hidden modules may be resolved, and the
    generated GHC.Essentials import is the one import resolved with
    `LookupSystem`. A user-written import is always resolved with
    `LookupUser`, and so still cannot name a hidden module.

    The scope is derived from the provenance of the import
    (`importDeclLookupScope`), so a call site cannot pick the wrong one.
-}

{-
************************************************************************
*                                                                      *
              Groups of keys
*                                                                      *
************************************************************************

NOTE: @Eq@ and @Text@ do need to appear in @standardClasses@
even though every numeric class has these two as a superclass,
because the list of ambiguous dictionaries hasn't been simplified.
-}

numericClassKeys :: [KnownKey]
numericClassKeys
  = checkKnownKeys
      [ numClassKey
      , realClassKey
      , integralClassKey
      ]
    ++ fractionalClassKeys

fractionalClassKeys :: [KnownKey]
fractionalClassKeys
  = checkKnownKeys
        [ fractionalClassKey
        , floatingClassKey
        , realFracClassKey
        , realFloatClassKey
        ]

-- The "standard classes" are used in defaulting (Haskell 98 report 4.3.4),
-- and are: "classes defined in the Prelude or a standard library"
standardClassKeys :: [KnownKey]
standardClassKeys
  = derivableClassKeys
    ++ numericClassKeys
    ++ checkKnownKeys
          [ functorClassKey
          , monadClassKey, monadPlusClassKey, monadFailClassKey
          , semigroupClassKey, monoidClassKey
          , isStringClassKey
          , applicativeClassKey, foldableClassKey
          , traversableClassKey, alternativeClassKey
          ]

{-
@derivableClassKeys@ is also used in checking \tr{deriving} constructs
(@GHC.Tc.Deriv@).
-}

derivableClassKeys :: [KnownKey]
derivableClassKeys
  = checkKnownKeys [ eqClassKey, ordClassKey, enumClassKey, ixClassKey
                   , boundedClassKey, showClassKey, readClassKey ]

interactiveClassKeys :: [KnownKey]
-- These are the "interactive classes" that are consulted when doing
-- defaulting. Does not include Num or IsString, which have special
-- handling.
interactiveClassKeys
  = checkKnownKeys [ showClassKey, eqClassKey, ordClassKey
                   , foldableClassKey, traversableClassKey ]

checkKnownKeys :: [KnownKey] -> [KnownKey]
-- An assertion check, that checks that these alleged known-keys do
-- actually appear in the knownKeyTable.
#ifdef DEBUG
checkKnownKeys keys
  | null bad_keys = keys
  | otherwise     = pprPanic "checkKnownKeys" (vcat (map pprKnownKey bad_keys))
  where
    bad_keys = filter (not . (`elemUFM` knownKeyUniqMap)) keys
#else
checkKnownKeys keys = keys
#endif

isNumericClass, isStandardClass :: Class -> Bool
isNumericClass     clas = classKey clas `is_elem` numericClassKeys
isStandardClass    clas = classKey clas `is_elem` standardClassKeys

is_elem :: Eq a => a -> [a] -> Bool
is_elem = isIn "is_X_Class"


{- *********************************************************************
*                                                                      *
                     Wired-in things
*                                                                      *
************************************************************************

Note [Overview of wired-in things]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
* Wired-in things are Ids/TyCons that are completely known to the compiler.
  They are global values in GHC, (e.g.  listTyCon :: TyCon).

* A wired-in Name contains the thing itself inside the Name:
        see Name.wiredInNameTyThing_maybe
  (E.g. listTyConName contains listTyCon.

* The name cache is initialised with (the names of) all wired-in things
  (except tuples and sums; see Note [Infinite families of known-key names])

* The type environment itself contains no wired in things. The type
  checker sees if the Name is wired in before looking up the name in
  the type environment.

* GHC.Iface.Make prunes out wired-in things before putting them in an interface file.
  So interface files never contain wired-in things.

See also
  - Note [Drop wired-in things] in GHC.Iface.Tidy
  - Note [Loading instances for wired-in things] in GHC.Iface.Load
  - Note [Related uniques for wired-in things] in GHC.Builtin.Uniques
  - Note [Declarations for wired-in things] in GHC.Tc.TyCl
-}

-- | This list is used to ensure that when you say "Prelude.map" in your source
-- code, or in an interface file, you get a Name with the correct known key (See
-- also Note [Overview of known entities] in GHC.Builtin)
wiredInNames :: [Name]
wiredInNames
  | debugIsOn
  , Just badNamesDoc <- wiredInNamesOkay all_names
  = pprPanic "badAllKnownKeyNames" badNamesDoc
  | debugIsOn  -- Check that there are no duplicate names in built-in rules
               -- (#28044)
  , dups@(_:_) <- findDupsEq (==) (map fst typeNatCoAxiomRulesList)
  = pprPanic "Built-in family rules that share a name"
      (ppr (map NE.head dups))
  | otherwise
  = all_names
  where
    all_names =
      concat [ concatMap wired_tycon_kk_names primTyCons
             , concatMap wired_tycon_kk_names wiredInTyCons
             , concatMap wired_tycon_kk_names boxWiredInTyCons
             , concatMap wired_tycon_kk_names typeNatTyCons
             , map idName wiredInIds
             , map idName allThePrimOpIds
             , map (idName . primOpWrapperId) allThePrimOps
               -- Actually the primop wrapper Ids have External Names, not WiredIn,
               -- but we still want to populate the OrigNameCache with them
             , wired_in_names
             ]
    -- All of the names associated with a wired-in TyCon.
    -- This includes the TyCon itself, its DataCons and promoted TyCons.
    wired_tycon_kk_names :: TyCon -> [Name]
    wired_tycon_kk_names tc =
        tyConName tc : (rep_names tc ++ implicits)
      where implicits = concatMap thing_kk_names (implicitTyConThings tc)

    wired_datacon_kk_names :: DataCon -> [Name]
    wired_datacon_kk_names dc =
      dataConName dc : rep_names (promoteDataCon dc)

    thing_kk_names :: TyThing -> [Name]
    thing_kk_names (ATyCon tc)                 = wired_tycon_kk_names tc
    thing_kk_names (AConLike (RealDataCon dc)) = wired_datacon_kk_names dc
    thing_kk_names thing                       = [getName thing]

    -- These can't be just known-key because they are defined in the ghc
    -- package (thus can't be exported from GHC.Essentials).
    wired_in_names = [pluginTyConName, frontendPluginTyConName]

    -- The TyConRepName for a known-key TyCon has a known key,
    -- but isn't itself an implicit thing.  Yurgh.
    -- NB: if any of the wired-in TyCons had record fields, the record
    --     field names would be in a similar situation.  Ditto class ops.
    --     But it happens that there aren't any
    rep_names tc = case tyConRepName_maybe tc of
                        Just n  -> [n]
                        Nothing -> []

-- | Check the known-key names list of consistency.
-- (a) Unique is in-range
-- (b) Distinct uniques
wiredInNamesOkay :: [Name] -> Maybe SDoc
wiredInNamesOkay all_names
  | ns@(_:_) <- filter (not . isValidKnownKeyUnique . getUnique) all_names
  = Just $ text "    Out-of-range known-key uniques: " <>
           brackets (pprWithCommas (ppr . nameOccName) ns)
  | null badNamesPairs
  = Nothing
  | otherwise
  = Just badNamesDoc
  where
    namesEnv      = foldl' (\m n -> extendNameEnv_Acc (:) Utils.singleton m n n)
                           emptyUFM all_names
    badNamesEnv   = filterNameEnv (\ns -> ns `lengthExceeds` 1) namesEnv
    badNamesPairs = nonDetUFMToList badNamesEnv
      -- It's OK to use nonDetUFMToList here because the ordering only affects
      -- the message when we get a panic
    badNamesDoc :: SDoc
    badNamesDoc  = vcat $ map pairToDoc badNamesPairs

    pairToDoc :: (Unique, [Name]) -> SDoc
    pairToDoc (uniq, ns) = text "        " <>
                           pprUniqueAlways uniq <>
                           text ": " <>
                           brackets (pprWithCommas (ppr . nameOccName) ns)

-- | Maps 'Unique's to wired-in known-key names.
--
-- The type is @UniqFM Name Name@ to denote that the 'Unique's used
-- in the domain are 'Unique's associated with 'Name's (as opposed
-- to some other namespace of 'Unique's).
wiredInNamesMap :: UniqFM Name Name
wiredInNamesMap = listToIdentityUFM wiredInNames

-- | Given a 'Unique' lookup any associated arbitrary SDoc's to be displayed by
-- GHCi's ':info' command.
lookupKnownNameInfo :: Name -> SDoc
lookupKnownNameInfo name = case lookupUFM knownNamesInfo (getUnique name) of
    -- If we do find a doc, we add comment delimiters to make the output
    -- of ':info' valid Haskell.
    Nothing  -> empty
    Just doc -> vcat [text "{-", doc, text "-}"]

-- A map from Uniques to SDocs, used in GHCi's ':info' command. (#12390)
knownNamesInfo :: UniqFM KnownKey SDoc
knownNamesInfo = unitUFM coercibleTyConKey $
    vcat [ text "Coercible is a special constraint with custom solving rules."
         , text "It is not a class."
         , text "Please see section `The Coercible constraint`"
         , text "of the user's guide for details." ]

{-
We let a lot of "non-standard" values be visible, so that we can make
sense of them in interface pragmas. It's cool, though they all have
"non-standard" names, so they won't get past the parser in user code.
-}

{-
************************************************************************
*                                                                      *
     allNameStrings
*                                                                      *
************************************************************************
-}

allNameStrings :: Inf.Infinite String
-- Infinite list of a,b,c...z, aa, ab, ac, ... etc
allNameStrings = Inf.allListsOf ['a'..'z']

allNameStringList :: [String]
-- Infinite list of a,b,c...z, aa, ab, ac, ... etc
allNameStringList = Inf.toList allNameStrings

{-
************************************************************************
*                                                                      *
\subsection{Local Names}
*                                                                      *
************************************************************************

This *local* name is used by the interactive stuff
-}

itName :: Unique -> SrcSpan -> Name
itName uniq loc = mkInternalName uniq (mkOccNameFS varName (fsLit "it")) loc

-- mkUnboundName makes a place-holder Name; it shouldn't be looked at except possibly
-- during compiler debugging.
mkUnboundName :: OccName -> Name
mkUnboundName occ = mkInternalName unboundKey occ noSrcSpan

isUnboundName :: Name -> Bool
isUnboundName name = name `hasKey` unboundKey


{-
************************************************************************
*                                                                      *
            Built-in keys
*                                                                      *
**********************************************************************-}

-- | Is this the 'I#' constructor of @data Int = I# Int#@, or the 'BoxInt'
-- boxing constructor of the 'IntRep' reduct of 'Box'?
-- See Note [Boxing constructors] in GHC.Builtin.WiredIn.Types.Box.
maybeIntLikeCon :: DataCon -> Bool
maybeIntLikeCon dc

  -- I#
  | dc `hasKey` intDataConKey
  = True

  -- BoxInt (the only boxing data constructor whose field has 'IntRep')
  | isBoxingDataCon dc
  , [Scaled _ arg_ty] <- dataConRepArgTys dc
  , [IntRep] <- typePrimRep arg_ty
  = True

  | otherwise
  = False

-- | Is this the 'C#' constructor of @data Char = C# Char#@?
maybeCharLikeCon :: DataCon -> Bool
maybeCharLikeCon dc = dc `hasKey` charDataConKey
  -- NB: we don't allow the 'BoxWord' boxing data constructor,
  -- as that doesn't give us a way to distinguish 'Char#' from 'Word#'.
