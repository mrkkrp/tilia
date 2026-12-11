{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a module's source says about the fixities of its operators: what it
-- declares, exports and imports.
module Tilia.Fixity.Source
  ( -- * Module declarations
    declaredFixities,
    fixityDeclarations,
    declaredNamespaces,
    moduleName,

    -- * Module exports
    ExportItem (..),
    moduleExports,
    declaredMembers,
    listedMembers,

    -- * Module imports
    Import (..),
    ImportItem (..),
    moduleImports,
    importedFrom,

    -- * Module summaries
    ModuleSummary (..),
    summarize,
  )
where

import Control.DeepSeq (NFData)
import Data.Choice (Choice, isTrue)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Data.FastString (unpackFS)
import GHC.Generics (Generic)
import GHC.Hs hiding (Fixity, OpName)
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (StringLiteral (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)

import Tilia.Fixity
import Tilia.Span.Ghc (spanOf)

----------------------------------------------------------------------------
-- Module declarations

-- | The fixities a module declares for its own operators.
declaredFixities :: HsModule GhcPs -> Fixities
declaredFixities = Map.fromList . fixityDeclarations

-- | Every fixity declaration of a module, more than one for an operator
-- where its CPP branches, parsed together, each declare one.
fixityDeclarations :: HsModule GhcPs -> [((Namespace, OpName), Fixity)]
fixityDeclarations hsModule =
  [ ((namespace, op), fixity)
  | (specifier, op, fixity) <-
      concatMap (fromDecl . unLoc) (hsmodDecls hsModule),
    namespace <- namespacesOf specifier op
  ]
  where
    (types, terms) = declaredNamespaces hsModule
    namespacesOf specifier op = case specifier of
      TypeNamespaceSpecifier _ -> [InTypes]
      DataNamespaceSpecifier _ -> [InTerms]
      NoNamespaceSpecifier ->
        case ( [InTypes | Set.member op types]
                 <> [InTerms | Set.member op terms]
             ) of
          [] -> [InTypes, InTerms]
          found -> found

    fromDecl = \case
      SigD _ sig -> fromSig sig
      TyClD _ ClassDecl{tcdSigs} -> concatMap (fromSig . unLoc) tcdSigs
      _ -> []
    fromSig = \case
      FixSig _ (FixitySig specifier names fixity) ->
        [(specifier, opName (unLoc n), fromGhcFixity fixity) | n <- names]
      _ -> []

-- | The names a module declares among types, and those it declares among
-- terms.
declaredNamespaces :: HsModule GhcPs -> (Set OpName, Set OpName)
declaredNamespaces hsModule =
  ( Set.fromList (concatMap (types . unLoc) decls),
    Set.fromList (concatMap (terms . unLoc) decls)
  )
  where
    decls = hsmodDecls hsModule
    types = \case
      TyClD _ d -> case d of
        FamDecl _ FamilyDecl{fdLName} -> [opName (unLoc fdLName)]
        SynDecl{tcdLName} -> [opName (unLoc tcdLName)]
        DataDecl{tcdLName} -> [opName (unLoc tcdLName)]
        ClassDecl{tcdLName, tcdATs} ->
          opName (unLoc tcdLName)
            : [opName (unLoc (fdLName (unLoc f))) | f <- tcdATs]
      _ -> []
    terms = \case
      ValD _ b@(PatSynBind _ PSB{psb_args = RecCon fields}) ->
        fmap opName (collectHsBindBinders CollNoDictBinders b)
          <> [opName (unLoc (foLabel (recordPatSynField f))) | f <- fields]
      ValD _ b -> fmap opName (collectHsBindBinders CollNoDictBinders b)
      SigD _ sig -> signedNames sig
      ForD _ f -> [opName (unLoc (fd_name f))]
      TyClD _ d@DataDecl{} -> fmap snd (membersOf d)
      TyClD _ ClassDecl{tcdSigs} -> concatMap (signedNames . unLoc) tcdSigs
      d -> concatMap (constructorsOf . snd) (dataInstances d)

-- | The members of the type or class a declaration declares, by
-- namespace: a data type's constructors and record fields, a class's
-- methods and associated families.
--
-- These are what @T(..)@ stands for, and each of them can carry a fixity of
-- its own—@:|@ is a constructor and @infixr 5@ all the same.
membersOf :: TyClDecl GhcPs -> [(Namespace, OpName)]
membersOf = \case
  DataDecl{tcdDataDefn} -> fmap (InTerms,) (constructorsOf tcdDataDefn)
  ClassDecl{tcdSigs, tcdATs} ->
    fmap (InTerms,) (concatMap (signedNames . unLoc) tcdSigs)
      <> [(InTypes, opName (unLoc (fdLName (unLoc f)))) | f <- tcdATs]
  _ -> []

-- | The data instances a declaration makes, each with its family: its own,
-- or those of a class instance.
dataInstances :: HsDecl GhcPs -> [(OpName, HsDataDefn GhcPs)]
dataInstances = \case
  InstD _ (DataFamInstD _ d) -> [instanceOf d]
  InstD _ (ClsInstD _ ClsInstDecl{cid_datafam_insts}) ->
    fmap (instanceOf . unLoc) cid_datafam_insts
  _ -> []
  where
    instanceOf :: DataFamInstDecl GhcPs -> (OpName, HsDataDefn GhcPs)
    instanceOf (DataFamInstDecl FamEqn{feqn_tycon, feqn_rhs}) =
      (opName (unLoc feqn_tycon), feqn_rhs)

-- | The constructors and record fields a data definition declares.
constructorsOf :: HsDataDefn GhcPs -> [OpName]
constructorsOf = concatMap (fromCon . unLoc) . consOf . dd_cons
  where
    consOf :: DataDefnCons (LConDecl GhcPs) -> [LConDecl GhcPs]
    consOf = toList

    fromCon :: ConDecl GhcPs -> [OpName]
    fromCon = \case
      ConDeclGADT{con_names, con_g_args} ->
        fmap (opName . unLoc) (toList con_names) <> case con_g_args of
          RecConGADT _ fields -> fieldNames fields
          _ -> []
      ConDeclH98{con_name, con_args} ->
        opName (unLoc con_name) : case con_args of
          RecCon fields -> fieldNames fields
          _ -> []

    fieldNames :: LocatedL [LHsConDeclRecField GhcPs] -> [OpName]
    fieldNames fields =
      [ opName (unLoc (foLabel (unLoc n)))
      | f <- unLoc fields,
        n <- cdrf_names (unLoc f)
      ]

-- | The names a signature is about, leaving fixity declarations aside.
signedNames :: Sig GhcPs -> [OpName]
signedNames = \case
  TypeSig _ ns _ -> fmap (opName . unLoc) ns
  ClassOpSig _ _ ns _ -> fmap (opName . unLoc) ns
  PatSynSig _ ns _ -> fmap (opName . unLoc) ns
  _ -> []

-- | Every name a module defines itself.
--
-- Not the same question as 'declaredFixities', which is about @infix@
-- declarations. This one is asked of an export list: a name a module
-- exports and also defines needs no chasing, and one it merely reexports
-- does.
declaredNames :: HsModule GhcPs -> Set (Namespace, OpName)
declaredNames hsModule = Set.map (InTypes,) types <> Set.map (InTerms,) terms
  where
    (types, terms) = declaredNamespaces hsModule

-- | The module's own name, if it declares one.
moduleName :: HsModule GhcPs -> Maybe Text
moduleName = fmap (T.pack . moduleNameString . unLoc) . hsmodName

----------------------------------------------------------------------------
-- Module exports

-- | One entry of a module's export list.
data ExportItem
  = -- | A name, which may or may not be declared in this module, in the
    -- namespace the list writes it in, under the qualifier it was written
    -- with if it was written with one.
    ExportName Namespace (Maybe Text) OpName
  | -- | @T(..)@: the name, and with it whatever the module has to give
    -- under that name. Which names those are cannot be read off the list;
    -- it takes the declaration of @T@, or the module @T@ came from.
    ExportAll (Maybe Text) OpName
  | -- | @T(a, b)@: the name, and the members written out beside it.
    ExportSome (Maybe Text) OpName [OpName]
  | -- | @module M@, re-exporting everything that module brought in.
    ExportModule Text
  deriving (Eq, Show, Generic)

instance NFData ExportItem

-- | A module's export list, or 'Nothing' if it has none.
moduleExports :: HsModule GhcPs -> Maybe [ExportItem]
moduleExports =
  fmap (concatMap (fromIE . unLoc) . unLoc) . hsmodExports
  where
    fromIE = \case
      IEVar _ n _ -> [as (ExportName InTerms) n]
      IEThingAbs _ n _ -> [as (ExportName InTypes) n]
      IEThingAll _ n _ -> [as ExportAll n]
      IEThingWith _ n wildcard ns _ ->
        [as ExportAll n | IEWildcard _ <- [wildcard]]
          <> [as ExportSome n (fmap (opName . ieWrappedName . unLoc) ns)]
      IEModuleContents _ m ->
        [ExportModule (T.pack (moduleNameString (unLoc m)))]
      _ -> []
    as item n =
      let rdr = ieWrappedName (unLoc n)
       in item (qualifierOf rdr) (opName rdr)

-- | The members of each type or class a module declares but a data family,
-- and of each data family it gives instances of.
declaredMembers :: HsModule GhcPs -> Map OpName (Set (Namespace, OpName))
declaredMembers =
  Map.fromListWith Set.union . concatMap (fromDecl . unLoc) . hsmodDecls
  where
    fromDecl = \case
      TyClD _ (FamDecl _ FamilyDecl{fdInfo = DataFamily}) -> []
      TyClD _ d ->
        [(opName (unLoc (tyClDeclLName d)), Set.fromList (membersOf d))]
      d ->
        [ (family, Set.fromList (fmap (InTerms,) (constructorsOf defn)))
        | (family, defn) <- dataInstances d
        ]

-- | The members a module's export list offers with each name, in both
-- namespaces where the list names one the module does not declare.
listedMembers :: HsModule GhcPs -> Map OpName (Set (Namespace, OpName))
listedMembers hsModule = case hsmodExports hsModule of
  Nothing -> declared
  Just items ->
    Map.fromListWith Set.union (concatMap (fromIE . unLoc) (unLoc items))
  where
    declared = declaredMembers hsModule
    fromIE = \case
      IEThingAbs _ n _ -> [(nameOf n, Set.empty)]
      IEThingAll _ n _ -> whole n
      IEThingWith _ n wildcard ns _ ->
        (nameOf n, Set.fromList (concatMap (listed (nameOf n) . nameOf) ns))
          : concat [whole n | IEWildcard _ <- [wildcard]]
      _ -> []
    whole n = [(nameOf n, kids) | Just kids <- [Map.lookup (nameOf n) declared]]
    listed parent kid =
      case filter ((== kid) . snd) (foldMap toList (Map.lookup parent declared)) of
        [] -> [(InTypes, kid), (InTerms, kid)]
        found -> found
    nameOf = opName . ieWrappedName . unLoc

----------------------------------------------------------------------------
-- Module imports

-- | One import declaration, reduced to what bears on fixity.
data Import = Import
  { -- | The module being imported.
    importModule :: Text,
    -- | The package the import names, as in @import \"base\" Data.List@,
    -- if it names one.
    importPackage :: Maybe Text,
    -- | Whether it is @qualified@, bringing no unqualified names in.
    importQualified :: Bool,
    -- | The name qualified uses go through: the alias if there is one,
    -- otherwise the module's own name.
    importAlias :: Text,
    -- | The explicit list, if there is one, and whether it is a @hiding@
    -- list.
    --
    -- Kept as written rather than as a set of names, because @T(..)@ says
    -- what it brings in only once the module it comes from has been asked.
    importNames :: Maybe (Bool, [ImportItem])
  }
  deriving (Eq, Ord, Show, Generic)

instance NFData Import

-- | One entry of an import list.
data ImportItem
  = -- | A plain name, in the namespace the list writes it in.
    ImportedName Namespace OpName
  | -- | @T(..)@: the name, and every member the module offers with it.
    ImportedAll OpName
  | -- | @T(a, b)@: the name and the members written out beside it.
    ImportedSome OpName [OpName]
  deriving (Eq, Ord, Show, Generic)

instance NFData ImportItem

-- | The imports of a module, all its configurations taken together.
moduleImports ::
  -- | Whether @ImplicitPrelude@ is on.
  Choice "implicitPrelude" ->
  -- | The module's configurations, parsed.
  NonEmpty (HsModule GhcPs) ->
  [Import]
moduleImports implicitPrelude configurations = prelude <> written
  where
    written =
      nubOrd
        ( fmap
            (fromDecl . unLoc)
            (sortOn spanOf (concatMap hsmodImports configurations))
        )
    prelude
      | not (isTrue implicitPrelude) = []
      | any ((== "Prelude") . importModule) written = []
      | otherwise =
          [ Import
              { importModule = "Prelude",
                importPackage = Nothing,
                importQualified = False,
                importAlias = "Prelude",
                importNames = Nothing
              }
          ]
    fromDecl d =
      Import
        { importModule = modName (unLoc (ideclName d)),
          importPackage = case ideclPkgQual d of
            RawPkgQual literal -> Just (T.pack (unpackFS (sl_fs literal)))
            NoRawPkgQual -> Nothing,
          importQualified = ideclQualified d /= NotQualified,
          importAlias =
            maybe (modName (unLoc (ideclName d))) (modName . unLoc) (ideclAs d),
          importNames = fromList <$> ideclImportList d
        }
    fromList (interpretation, names) =
      ( interpretation == EverythingBut,
        mapMaybe (importedItem . unLoc) (unLoc names)
      )
    modName = T.pack . moduleNameString

-- | The module an import names: the package it names, if it names one,
-- and the module's name.
importedFrom :: Import -> (Maybe Text, Text)
importedFrom i = (importPackage i, importModule i)

-- | One entry of an import list, as written.
importedItem :: IE GhcPs -> Maybe ImportItem
importedItem = \case
  IEVar _ n _ -> Just (ImportedName InTerms (nameOf n))
  IEThingAbs _ n _ -> Just (ImportedName (namespaceOf n) (nameOf n))
  IEThingAll _ n _ -> Just (ImportedAll (nameOf n))
  IEThingWith _ n _ ns _ -> Just (ImportedSome (nameOf n) (fmap nameOf ns))
  _ -> Nothing
  where
    nameOf :: LIEWrappedName GhcPs -> OpName
    nameOf = opName . ieWrappedName . unLoc
    namespaceOf :: LIEWrappedName GhcPs -> Namespace
    namespaceOf n = case unLoc n of
      IEData{} -> InTerms
      _ -> InTypes

----------------------------------------------------------------------------
-- Module summaries

-- | What one CPP configuration of a module read from source says, whether
-- the module is the project's own or comes out of a tarball.
data ModuleSummary = ModuleSummary
  { -- | The name it gives itself, if it gives one.
    summaryName :: Maybe Text,
    -- | Its export list, if it has one.
    summaryExports :: Maybe [ExportItem],
    -- | Its imports, an implicit Prelude among them.
    summaryImports :: [Import],
    -- | The fixities it declares.
    summaryFixities :: Fixities,
    -- | Every name it defines.
    summaryNames :: Set (Namespace, OpName),
    -- | The members of each type or class it declares.
    summaryDeclaredMembers :: Map OpName (Set (Namespace, OpName)),
    -- | The members its export list offers with each name.
    summaryListedMembers :: Map OpName (Set (Namespace, OpName)),
    -- | Whether a declaration splice at its top level, or a file it
    -- includes that was not read, may declare more.
    summarySpliced :: Bool
  }
  deriving (Eq, Show, Generic)

instance NFData ModuleSummary

-- | Summarize a module.
summarize ::
  -- | Whether @ImplicitPrelude@ is on.
  Choice "implicitPrelude" ->
  -- | Parsed module.
  HsModule GhcPs ->
  -- | Module summary.
  ModuleSummary
summarize implicitPrelude hsModule =
  ModuleSummary
    { summaryName = moduleName hsModule,
      summaryExports = moduleExports hsModule,
      summaryImports = moduleImports implicitPrelude (pure hsModule),
      summaryFixities = declaredFixities hsModule,
      summaryNames = declaredNames hsModule,
      summaryDeclaredMembers = declaredMembers hsModule,
      summaryListedMembers = listedMembers hsModule,
      summarySpliced =
        any (\case L _ SpliceD{} -> True; _ -> False) (hsmodDecls hsModule)
    }
