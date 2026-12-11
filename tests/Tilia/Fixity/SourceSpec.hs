{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | What a module's source says it declares, exports and imports.
module Tilia.Fixity.SourceSpec (spec) where

import Data.Choice (pattern Isn't)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Test.Hspec

import Tilia.Fixity
import Tilia.Fixity.Source
import Tilia.Parser
import Tilia.TestUtils (parsed)

spec :: Spec
spec = do
  describe "what a module declares" $ do
    it "reads a left-associative declaration" $
      declaredIn "module M where\ninfixl 6 <+>\n"
        `shouldBe` [(OpName "<+>", Fixity LeftAssoc 6)]

    it "reads a right-associative declaration" $
      declaredIn "module M where\ninfixr 5 <>>\n"
        `shouldBe` [(OpName "<>>", Fixity RightAssoc 5)]

    it "reads a non-associative declaration" $
      declaredIn "module M where\ninfix 4 ===\n"
        `shouldBe` [(OpName "===", Fixity NoAssoc 4)]

    it "reads several operators from one declaration" $
      declaredIn "module M where\ninfixl 7 <.>, <:>\n"
        `shouldBe` [ (OpName "<.>", Fixity LeftAssoc 7),
                     (OpName "<:>", Fixity LeftAssoc 7)
                   ]

    it "reads a backticked function name" $
      declaredIn "module M where\ninfixl 7 `quot`\n"
        `shouldBe` [(OpName "quot", Fixity LeftAssoc 7)]

    it "finds nothing when nothing is declared" $
      declaredIn "module M where\nx = 1\n" `shouldBe` []

    it "reads a declaration that appears after its use" $
      declaredIn "module M where\ny = a <+> b\ninfixl 6 <+>\n"
        `shouldBe` [(OpName "<+>", Fixity LeftAssoc 6)]

    it "reads one a class makes about its own method" $
      declaredIn
        "module M where\nclass C a where\n  infixr 8 .=\n  (.=) :: a -> a -> Int\n"
        `shouldBe` [(OpName ".=", Fixity RightAssoc 8)]

    it "reads those at the margin and in a class together" $
      declaredIn
        "module M where\ninfixl 1 <+>\nclass C a where\n  infixr 8 .=\n  (.=) :: a -> a -> Int\n"
        `shouldBe` [ (OpName ".=", Fixity RightAssoc 8),
                     (OpName "<+>", Fixity LeftAssoc 1)
                   ]

    it "leaves a declaration local to a binding where it is" $
      declaredIn "module M where\nf = g\n  where\n    infixr 3 ###\n    g = 1\n"
        `shouldBe` []

  describe "which namespace a declaration governs" $ do
    it "gives a type operator's fixity to types" $
      declaredWithNamespaces
        "module M where\ninfixr 4 :>\ndata a :> b = Sub a b\n"
        `shouldBe` [((InTypes, OpName ":>"), Fixity RightAssoc 4)]

    it "gives a value operator's fixity to terms" $
      declaredWithNamespaces "module M where\ninfixl 6 <+>\na <+> b = a\n"
        `shouldBe` [((InTerms, OpName "<+>"), Fixity LeftAssoc 6)]

    it "gives a data instance constructor's fixity to terms" $
      declaredWithNamespaces
        "{-# LANGUAGE TypeFamilies #-}\nmodule M where\ninfixr 5 :>\n\
        \data family F a\ndata instance F Int = Int :> Int\n"
        `shouldBe` [((InTerms, OpName ":>"), Fixity RightAssoc 5)]

    it "gives a pattern synonym's fixity to terms" $
      declaredWithNamespaces
        "{-# LANGUAGE PatternSynonyms #-}\nmodule M where\ninfixl 5 :>\npattern x :> y = (x, y)\n"
        `shouldBe` [((InTerms, OpName ":>"), Fixity LeftAssoc 5)]

    it "honours a declaration that names the type namespace itself" $
      declaredWithNamespaces "module M where\ninfixr 4 type :>\n"
        `shouldBe` [((InTypes, OpName ":>"), Fixity RightAssoc 4)]

    it "honours one that names the data namespace" $
      declaredWithNamespaces "module M where\ninfixr 4 data :>\n"
        `shouldBe` [((InTerms, OpName ":>"), Fixity RightAssoc 4)]

    it "gives both to a name the module declares in neither" $
      declaredWithNamespaces "module M where\ninfixr 4 <?>\n"
        `shouldBe` [ ((InTypes, OpName "<?>"), Fixity RightAssoc 4),
                     ((InTerms, OpName "<?>"), Fixity RightAssoc 4)
                   ]

    it "gives both to a name the module declares in both" $
      declaredWithNamespaces
        "module M where\ninfixr 4 :>\ndata a :> b = a :> b\n"
        `shouldBe` [ ((InTypes, OpName ":>"), Fixity RightAssoc 4),
                     ((InTerms, OpName ":>"), Fixity RightAssoc 4)
                   ]

    it "gives a class's fixity to types and its method's to terms" $
      declaredWithNamespaces
        "module M where\ninfixl 3 <%>\nclass a <%> b where\n  infixl 7 .=\n  (.=) :: a -> b -> Int\n"
        `shouldBe` [ ((InTypes, OpName "<%>"), Fixity LeftAssoc 3),
                     ((InTerms, OpName ".="), Fixity LeftAssoc 7)
                   ]

  describe "what a module says it exports" $ do
    it "has nothing to say about a module with no export list" $
      exportsOfSource "module M where\nf = 1\n" `shouldBe` Nothing

    it "keeps the qualifier a name was written under" $
      exportsOfSource "module M ((Disp.<+>)) where\n"
        `shouldBe` Just [ExportName InTerms (Just "Disp") (OpName "<+>")]

    it "has none for a name written plainly" $
      exportsOfSource "module M ((<+>)) where\n"
        `shouldBe` Just [ExportName InTerms Nothing (OpName "<+>")]

    it "reads a whole module passed on as the module it names" $
      exportsOfSource "module M (module Data.Map) where\n"
        `shouldBe` Just [ExportModule "Data.Map"]

    it "reads T (.., P) as T (..) and T (P) together" $
      exportsOfSource
        "{-# LANGUAGE PatternSynonyms #-}\nmodule M (T (.., P)) where\n"
        `shouldBe` Just
          [ ExportAll Nothing (OpName "T"),
            ExportSome Nothing (OpName "T") [OpName "P"]
          ]

  describe "the members of a name" $ do
    it "takes a type's constructors, among terms" $
      declaredMembersIn "module M where\ndata T = A | Int :| Int\n"
        `shouldBe` [ ( OpName "T",
                       [(InTerms, OpName ":|"), (InTerms, OpName "A")]
                     )
                   ]

    it "takes a record's fields, which may be operators, among terms" $
      declaredMembersIn "module M where\ndata T = T {(#) :: Int, name :: Int}\n"
        `shouldBe` [ ( OpName "T",
                       [ (InTerms, OpName "#"),
                         (InTerms, OpName "T"),
                         (InTerms, OpName "name")
                       ]
                     )
                   ]

    it "takes a GADT's constructors, among terms" $
      declaredMembersIn
        "module M where\ndata T where\n  A :: T\n  (:|) :: T -> T\n"
        `shouldBe` [ ( OpName "T",
                       [(InTerms, OpName ":|"), (InTerms, OpName "A")]
                     )
                   ]

    it "takes a class's methods, among terms" $
      declaredMembersIn
        "module M where\nclass C a where\n  (.=) :: a -> a -> Int\n  named :: a\n"
        `shouldBe` [ ( OpName "C",
                       [(InTerms, OpName ".="), (InTerms, OpName "named")]
                     )
                   ]

    it "takes a class's associated families, among types" $
      declaredMembersIn "module M where\nclass C a where\n  type F a\n"
        `shouldBe` [(OpName "C", [(InTypes, OpName "F")])]

    it "takes a data instance's constructors, under its family" $
      declaredMembersIn
        "{-# LANGUAGE TypeFamilies #-}\nmodule M where\n\
        \data family F a\ndata instance F Int = A | Int :| Int\n"
        `shouldBe` [ ( OpName "F",
                       [(InTerms, OpName ":|"), (InTerms, OpName "A")]
                     )
                   ]

    it "takes those of the data instances of a class instance" $
      declaredMembersIn
        "{-# LANGUAGE TypeFamilies #-}\nmodule M where\n\
        \instance C Int where\n  data F Int = A | Int :| Int\n"
        `shouldBe` [ ( OpName "F",
                       [(InTerms, OpName ":|"), (InTerms, OpName "A")]
                     )
                   ]

    it "takes a type synonym to have none" $
      declaredMembersIn "module M where\ntype T = Int\n"
        `shouldBe` [(OpName "T", [])]

    it "takes a type family to have none" $
      declaredMembersIn
        "{-# LANGUAGE TypeFamilies #-}\nmodule M where\ntype family F a\n"
        `shouldBe` [(OpName "F", [])]

    it "has nothing to say about a data family without its instances" $
      declaredMembersIn
        "{-# LANGUAGE TypeFamilies #-}\nmodule M where\ndata family F a\n"
        `shouldBe` []

    it "keeps to what an export list hands on" $
      listedMembersIn "module M (T (A)) where\ndata T = A | Int :| Int\n"
        `shouldBe` [(OpName "T", [(InTerms, OpName "A")])]

    it "hands on every member of a name exported with (..)" $
      listedMembersIn "module M (T (..)) where\ndata T = A | Int :| Int\n"
        `shouldBe` [ ( OpName "T",
                       [(InTerms, OpName ":|"), (InTerms, OpName "A")]
                     )
                   ]

    it "hands on every member of a name exported with (..) and the rest" $
      listedMembersIn
        "{-# LANGUAGE PatternSynonyms #-}\n\
        \module M (T (.., P)) where\ndata T = A | Int :| Int\npattern P = A\n"
        `shouldBe` [ ( OpName "T",
                       [ (InTypes, OpName "P"),
                         (InTerms, OpName ":|"),
                         (InTerms, OpName "A"),
                         (InTerms, OpName "P")
                       ]
                     )
                   ]

    it "says nothing of the members of a type it does not declare" $
      listedMembersIn "module M (T (..)) where\nimport Elsewhere\n"
        `shouldBe` []

    it "hands on no members of a name exported without them" $
      listedMembersIn
        "module M (T, U) where\nimport Elsewhere\ndata T = A | Int :| Int\n"
        `shouldBe` [(OpName "T", []), (OpName "U", [])]

  describe "what a module imports" $ do
    it "takes each listed name in the namespace the list writes it in" $
      fmap
        importNames
        ( moduleImports
            (Isn't #implicitPrelude)
            ( pure
                ( pmModule
                    ( parsed
                        "{-# LANGUAGE ExplicitNamespaces, PatternSynonyms #-}\nmodule M where\nimport N (f, (<+>), T, (:+:), type (.++), pattern P, data (:|))\n"
                    )
                )
            )
        )
        `shouldBe` [ Just
                       ( False,
                         [ ImportedName InTerms (OpName "f"),
                           ImportedName InTerms (OpName "<+>"),
                           ImportedName InTypes (OpName "T"),
                           ImportedName InTypes (OpName ":+:"),
                           ImportedName InTypes (OpName ".++"),
                           ImportedName InTerms (OpName "P"),
                           ImportedName InTerms (OpName ":|")
                         ]
                       )
                   ]

----------------------------------------------------------------------------
-- Helpers

-- | The fixities a module declares, by name alone.
--
-- One entry per operator: a fixity that governs both namespaces is one
-- declaration, however many places it lands in.
declaredIn :: Text -> [(OpName, Fixity)]
declaredIn =
  Map.toList
    . Map.fromList
    . fmap (\((_, op), fixity) -> (op, fixity))
    . declaredWithNamespaces

-- | The same, keeping the namespace each governs.
declaredWithNamespaces :: Text -> [((Namespace, OpName), Fixity)]
declaredWithNamespaces = Map.toList . declaredFixities . pmModule . parsed

-- | What a module's export list says, if it has one.
exportsOfSource :: Text -> Maybe [ExportItem]
exportsOfSource = moduleExports . pmModule . parsed

-- | The members of each name a module declares, by namespace, in a
-- settled order.
declaredMembersIn :: Text -> [(OpName, [(Namespace, OpName)])]
declaredMembersIn =
  fmap (fmap Set.toList) . Map.toList . declaredMembers . pmModule . parsed

-- | The same, as the module's export list hands them on.
listedMembersIn :: Text -> [(OpName, [(Namespace, OpName)])]
listedMembersIn =
  fmap (fmap Set.toList) . Map.toList . listedMembers . pmModule . parsed
