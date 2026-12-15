{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module Nixfmt.Pretty where

import Data.Char (isSpace)
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text (null, span, takeWhile)
import Nixfmt.Predoc (
  Doc,
  GroupAnn (..),
  Pretty,
  comment,
  disableMarker,
  emptyline,
  group,
  group',
  hardline,
  hardspace,
  hcat,
  line,
  line',
  nest,
  newline,
  offset,
  pretty,
  rawText,
  sepBy,
  softline,
  softline',
  surroundWith,
  text,
  textWidth,
  trailing,
  trailingComment,
  unexpandSpacing',
  verbatim,
  verbatimToEof,
 )
import Nixfmt.Types (
  Ann (..),
  Binder (..),
  Directive (..),
  Expression (..),
  Item (..),
  Items (..),
  LanguageElement (..),
  Leaf,
  ParamAttr (..),
  Parameter (..),
  Selector (..),
  SimpleSelector (..),
  StringPart (..),
  Term (..),
  Token (..),
  TrailingComment (..),
  Trivia,
  Trivium (..),
  Whole (..),
  ann,
  hasPreTrivia,
  hasTrivia,
  mapFirstToken,
  mapFirstToken',
  mapLastToken',
  matchFirstToken,
  tokenText,
 )
import Nixfmt.Util (isSpaces)
import Text.Megaparsec (Pos)
import Prelude hiding (String)

toLineComment :: TrailingComment -> Trivium
toLineComment (TrailingComment c) = LineComment $ " " <> c

-- If the token has some trailing comment after it, move that in front of the token
moveTrailingCommentUp :: Ann a -> Ann a
moveTrailingCommentUp a@Ann{preTrivia, trailComment = Just post} =
  a
    { preTrivia = preTrivia <> [toLineComment post],
      trailComment = Nothing
    }
moveTrailingCommentUp a = a

-- Prepend extra trivia to a token's existing preTrivia
prependTrivia :: Trivia -> Ann a -> Ann a
prependTrivia extra a@Ann{preTrivia} = a{preTrivia = extra <> preTrivia}

isLangAnnotation :: Trivium -> Bool
isLangAnnotation (LanguageAnnotation _) = True
isLangAnnotation _ = False

-- | Get the source line of the first token in a language element
firstTokenLine :: (LanguageElement a) => a -> Pos
firstTokenLine = snd . mapFirstToken' (\a -> (a, sourceLine a))

-- | Get the source line of the last token in a language element
lastTokenLine :: (LanguageElement a) => a -> Pos
lastTokenLine = snd . mapLastToken' (\a -> (a, sourceLine a))

instance Pretty TrailingComment where
  pretty (TrailingComment c) =
    hardspace <> trailingComment ("# " <> c) <> hardline

instance Pretty Trivium where
  pretty EmptyLine = emptyline
  pretty (LineComment c) = comment ("#" <> c) <> hardline
  pretty (LanguageAnnotation lang) = comment ("/* " <> lang <> " */") <> hardspace
  pretty (FormatDirective directive) = case directive of
    -- The disable directive itself is part of the raw region text captured
    -- where the region closes, so only a marker is emitted here
    Disable -> disableMarker
    -- No hardline: the raw text is the byte-exact end of the file
    DisabledToEof raw -> verbatimToEof raw
    Enable (Just raw) -> verbatim raw <> hardline
    -- A lone /*nixfmt:enable*/ without a matching disable is inert
    Enable Nothing -> comment "/*nixfmt:enable*/" <> hardline
  pretty (BlockComment isDoc c) =
    comment (if isDoc then "/**" else "/*")
      <> hardline
      -- Indent the comment using offset instead of nest
      <> offset 2 (hcat $ map prettyCommentLine c)
      <> comment "*/"
      <> hardline
    where
      prettyCommentLine :: Text -> Doc
      prettyCommentLine l
        | Text.null l = emptyline
        | otherwise = comment l <> hardline

instance (Pretty a) => Pretty (Item a) where
  pretty (Comments trivia) = pretty trivia
  pretty (Item x) = group x

-- Render items (for lists, attribute sets and let bindings) separated by the given separator
renderItems :: (Pretty a) => Doc -> Items a -> Doc
renderItems separator (Items items) = go items
  where
    go [] = mempty
    go [item] = pretty item
    -- Special case: language annotation comment followed by string item.
    -- The annotation may be preceded by other trivia (e.g. line comments),
    -- which we render normally before attaching the annotation to the string.
    go (Comments trivia : Item stringItem : rest)
      | (preceding, [LanguageAnnotation lang]) <- splitLangAnnotation trivia =
          pretty preceding
            <> pretty (LanguageAnnotation lang)
            <> hardspace
            <> group stringItem
            <> if null rest then mempty else separator <> go rest
    go (item : rest) =
      pretty item <> if null rest then mempty else separator <> go rest

    -- If the last element of a trivia sequence is a LanguageAnnotation,
    -- return it separately from the preceding trivia.
    splitLangAnnotation :: Trivia -> (Trivia, [Trivium])
    splitLangAnnotation trivia = case Seq.viewr trivia of
      (preceding Seq.:> la@(LanguageAnnotation _)) -> (preceding, [la])
      _ -> (trivia, [])

hasOnlyComments :: Items a -> Bool
hasOnlyComments (Items xs) = not (null xs) && all isComment xs
  where
    isComment (Comments _) = True
    isComment _ = False

-- Render a list given the separator between items
renderList :: Doc -> Ann Token -> Items Term -> Ann Token -> Doc
renderList itemSep paropen@Ann{trailComment = post} items parclose =
  pretty (paropen{trailComment = Nothing})
    <> surroundWith sur (nest $ pretty post <> renderItems itemSep items)
    <> pretty parclose
  where
    sur
      | sourceLine paropen /= sourceLine parclose = hardline -- If the brackets are on different lines, keep them like that
      | hasOnlyComments items = hardline -- If the list has only comments, use hardline to ensure idempotency. https://github.com/NixOS/nixfmt/issues/362
      | hasTrivia paropen && null items = hardline -- even if the comment got associated with the opening bracket, keep the hardline
      | null items = hardspace -- making sure we're not potentially adding extra newlines for empty lists
      | otherwise = line

instance Pretty Trivia where
  pretty [] = mempty
  -- Special case: if trivia consists only of a single language annotation, render it inline without a preceding hardline
  pretty [langAnnotation@(LanguageAnnotation _)] = pretty langAnnotation
  pretty trivia = hardline <> foldMap pretty trivia

instance (Pretty a) => Pretty (Ann a) where
  pretty Ann{preTrivia, value, trailComment} =
    pretty preTrivia <> pretty value <> pretty trailComment

instance Pretty SimpleSelector where
  pretty (IDSelector i) = pretty i
  pretty (InterpolSelector interpol) = pretty interpol
  pretty (StringSelector Ann{preTrivia, value, trailComment}) =
    pretty preTrivia <> prettySimpleString value <> pretty trailComment

instance Pretty Selector where
  pretty (Selector dot sel) =
    pretty dot <> pretty sel

instance Pretty Binder where
  -- `inherit bar` statement
  pretty (Inherit inherit Nothing ids semicolon) =
    group $
      pretty inherit
        <> sep
        <> nest (sepBy sep ids <> nosep <> pretty semicolon)
    where
      -- Only allow a single line if it's already on a single line and has few enough elements
      (sep, nosep) = if sourceLine inherit == sourceLine semicolon && length ids < 4 then (line, line') else (hardline, hardline)
  -- `inherit (foo) bar` statement
  pretty (Inherit inherit (Just source) ids semicolon) =
    group $
      pretty inherit
        <> nest
          ( group' RegularG (line <> pretty source)
              <> sep
              <> sepBy sep ids
              <> nosep
              <> pretty semicolon
          )
    where
      -- Only allow a single line if it's already on a single line and has few enough elements
      (sep, nosep) = if sourceLine inherit == sourceLine semicolon && length ids < 4 then (line, line') else (hardline, hardline)
  -- `foo = bar`
  pretty (Assignment selectors assign expr semicolon) =
    group $
      hcat selectors
        <> nest (hardspace <> pretty assign <> rhs)
        <> pretty semicolon
    where
      rhs =
        -- In most cases, the LHS of a binding is fairly short. This means that when the RHS
        -- overflows the line length limit, inserting a line break after the `=` does little good:
        -- It won't reduce the overall line length by much while making the code uglier.
        if length selectors <= 4 && all isSimpleSelector selectors
          then absorbRHS expr
          else line' <> group' Priority (absorbRHS expr)

-- Pretty a set
-- while we already pretty eagerly expand sets with more than one element,
-- in some situations even that is not sufficient. The wide parameter will
-- be even more eager at expanding, except for empty sets and inherit statements.
prettySet :: Bool -> (Maybe Leaf, Leaf, Items Binder, Leaf) -> Doc
-- Empty attribute set
prettySet _ (krec, paropen@(LoneAnn _), Items [], parclose@Ann{preTrivia = []}) =
  pretty (fmap (,hardspace) krec) <> pretty paropen <> sep <> pretty parclose
  where
    -- If the braces are on different lines, keep them like that
    sep = if sourceLine paropen /= sourceLine parclose then hardline else hardspace
-- Singleton sets are allowed to fit onto one line,
-- but apart from that always expand.
prettySet wide (krec, paropen@Ann{trailComment = post}, binders, parclose) =
  let !surrounded = surroundWith sep (nest $ pretty post <> renderItems hardline binders)
  in pretty (fmap (,hardspace) krec)
       <> pretty (paropen{trailComment = Nothing})
       <> surrounded
       <> pretty parclose
  where
    sep =
      if wide && not (null (unItems binders))
        -- If the braces are on different lines, keep them like that
        || sourceLine paropen /= sourceLine parclose
        then hardline
        else line

prettyTermWide :: Term -> Doc
prettyTermWide (Set krec paropen items parclose) = prettySet True (krec, paropen, items, parclose)
prettyTermWide t = prettyTerm t

-- | Pretty print a term without wrapping it in a group.
prettyTerm :: Term -> Doc
prettyTerm (Token t) = pretty t
prettyTerm (SimpleString Ann{preTrivia, value, trailComment}) = pretty preTrivia <> prettySimpleString value <> pretty trailComment
prettyTerm (IndentedString cut Ann{preTrivia, value, trailComment}) = pretty preTrivia <> prettyIndentedString cut value <> pretty trailComment
prettyTerm (Path p) = pretty p
prettyTerm (Selection term selectors rest) =
  pretty term
    <> sep
    <> hcat selectors
    <> pretty ((\(kw, def) -> softline <> nest (pretty kw <> hardspace <> pretty def)) <$> rest)
  where
    -- Selection (`foo.bar.baz`) case distinction on the first element (`foo`):
    sep = case term of
      -- Numeric literals need a space before `.` to avoid re-lexing as float (e.g. `1.a` vs `1 .a`)
      (Token Ann{value = Integer _}) -> hardspace
      (Token Ann{value = Float _}) -> hardspace
      -- If it is an ident, keep it all together
      (Token _) -> mempty
      -- If it is a parenthesized expression, maybe add a line break
      (Parenthesized{}) -> softline'
      -- Otherwise, very likely add a line break
      _ -> line'

-- Empty list
prettyTerm (List paropen@Ann{trailComment = Nothing} (Items []) parclose@Ann{preTrivia = []}) =
  pretty paropen <> sep <> pretty parclose
  where
    -- If the brackets are on different lines, keep them like that
    sep = if sourceLine paropen /= sourceLine parclose then hardline else hardspace
-- General list
-- Always expand if len > 1
prettyTerm (List paropen items parclose) =
  renderList hardline paropen items parclose
prettyTerm (Set krec paropen items parclose) = prettySet False (krec, paropen, items, parclose)
-- Parentheses
prettyTerm (Parenthesized paropen expr parclose@Ann{preTrivia = closePre}) =
  group $
    pretty (moveTrailingCommentUp paropen)
      <> nest (inner <> pretty closePre)
      <> pretty (parclose{preTrivia = []})
  where
    inner =
      case expr of
        -- Start on the same line for these
        _ | isAbsorbableExpr expr -> group $ absorbExpr False expr
        -- Parenthesized application
        (Application f a) -> prettyApp True mempty True f a
        -- Same thing for selections
        (Term (Selection t _ _)) | isAbsorbable t -> line' <> group expr <> line'
        (Term (Selection{})) -> group expr <> line'
        -- Start on a new line for the others
        _ -> line' <> group expr <> line'

instance Pretty Term where
  pretty l@List{} = group $ prettyTerm l
  pretty x = prettyTerm x

-- Does not move around comments, nor does it inject a trailing comma
instance Pretty ParamAttr where
  -- Simple parameter (no default)
  pretty (ParamAttr name Nothing maybeComma) =
    pretty name <> pretty maybeComma
  -- With ? default
  pretty (ParamAttr name (Just (qmark, def)) maybeComma) =
    group $
      pretty name
        <> hardspace
        <> nest (pretty qmark <> absorbRHS def)
        <> pretty maybeComma
  -- `...`
  pretty (ParamEllipsis ellipsis) =
    pretty ellipsis

-- Move comments around when switching from leading comma to trailing comma style:
-- `, name # foo` → `name, #foo`
-- This only works for lines where the comma does not already have comments associated with it
-- This assumes that all items already have a trailing comma from earlier pre-processing
moveParamAttrComment :: ParamAttr -> ParamAttr
-- Simple parameter
moveParamAttrComment (ParamAttr name@Ann{trailComment = Just comment'} Nothing (Just comma@(LoneAnn _))) =
  ParamAttr (name{trailComment = Nothing}) Nothing (Just (comma{trailComment = Just comment'}))
-- Parameter with default value
moveParamAttrComment (ParamAttr name (Just (qmark, def)) (Just comma@(LoneAnn _))) =
  ParamAttr name (Just (qmark, def')) (Just (comma{trailComment = comment'}))
  where
    -- Extract comment at the end of the line
    (def', comment') =
      mapLastToken'
        ( \case
            a@Ann{trailComment = Just comment''} -> (a{trailComment = Nothing}, Just comment'')
            a -> (a, Nothing)
        )
        def
moveParamAttrComment x = x

-- When a `, name` entry has some line comments before it, they are actually attached to the comment
-- of the preceding item. Move them to the next one
-- Also adds the trailing comma on the last element if necessary
moveParamsComments :: [ParamAttr] -> [ParamAttr]
moveParamsComments
  -- , name1
  -- # comment
  -- , name2
  ( (ParamAttr name maybeDefault (Just comma@Ann{preTrivia = trivia, trailComment = Nothing}))
      : (ParamAttr name'@Ann{preTrivia = trivia'} maybeDefault' maybeComma')
      : xs
    )
    | not (containsDirective trivia) =
        ParamAttr name maybeDefault (Just (comma{preTrivia = []}))
          : moveParamsComments (ParamAttr (name'{preTrivia = trivia <> trivia'}) maybeDefault' maybeComma' : xs)
-- This may seem like a nonsensical case, but keep in mind that blank lines also count as comments (trivia)
moveParamsComments
  -- , name
  -- # comment
  -- ellipsis
  [ ParamAttr name maybeDefault (Just comma@Ann{preTrivia = trivia, trailComment = Nothing}),
    ParamEllipsis ellipsis@Ann{preTrivia = trivia'}
    ]
    | not (containsDirective trivia) =
        [ ParamAttr name maybeDefault (Just (comma{preTrivia = []})),
          ParamEllipsis (ellipsis{preTrivia = trivia <> trivia'})
        ]
-- Inject a trailing comma on the last element if necessary
moveParamsComments [ParamAttr name@Ann{sourceLine} def Nothing] = [ParamAttr name def (Just (ann sourceLine TComma))]
moveParamsComments (x : xs) = x : moveParamsComments xs
moveParamsComments [] = []

-- | Whether the trivia contains a format directive.
containsDirective :: Trivia -> Bool
containsDirective = any $ \case
  FormatDirective _ -> True
  _ -> False

instance Pretty Parameter where
  -- Simple: `param`
  pretty (IDParameter i) = pretty i
  -- Empty attrs: `{}`
  pretty (SetParameter paramLeft bopen [] bclose paramRight) =
    pretty paramLeft
      <> group (pretty (moveTrailingCommentUp bopen) <> sep <> pretty bclose)
      <> pretty paramRight
    where
      -- If the braces are on different lines, keep them like that
      sep = if sourceLine bopen /= sourceLine bclose then hardline else hardspace

  -- Non-empty attrs: `{ stuff }`, `{ stuff }@param`, `param@{ stuff }`
  pretty (SetParameter paramLeft bopen attrs bclose paramRight) =
    pretty paramLeft
      <> group
        ( pretty (moveTrailingCommentUp bopen)
            <> surroundWith sep (nest $ sepBy sep $ handleTrailingComma $ map moveParamAttrComment $ moveParamsComments attrs)
            <> nest (pretty (preTrivia bclose))
            <> pretty (bclose{preTrivia = []})
        )
      <> pretty paramRight
    where
      -- pretty all ParamAttrs, but mark the trailing comma of the last element specially
      -- This is so that the trailing comma will only be printed in the expanded form
      handleTrailingComma :: [ParamAttr] -> [Doc]
      handleTrailingComma [] = []
      -- That's the case we're interested in
      handleTrailingComma [ParamAttr name maybeDefault (Just (LoneAnn TComma))] =
        [pretty (ParamAttr name maybeDefault Nothing) <> trailing ","]
      handleTrailingComma (x : xs) = pretty x : handleTrailingComma xs

      sep =
        if canFlattenAttrs bopen attrs bclose
          then line
          else hardline

-- Function application
-- Some example mapping of Nix code to Doc (using brackets as groups, but omitting the outermost group
-- and groups around the expressions for conciseness):
--
-- `f a` -> pre f line a post
-- `f g a` -> pre [f line g] line a post
-- `f g h a` -> pre [[f line g] line h] line a post
-- `f g h i a` -> pre [[[f line g] line h] line i] line a post
--
-- As you can see, it separates the elements by `line` whitespace. However, there are several tricks to make it look good:
-- 1. For each function call (imagine the fully parenthesised Nix code), we group it. Due to the greedy expansion
--    of groups this means that it will place as many function calls on the first line as possible, but then all the remaining
--    ones on a separate line each.
-- 2. Each argument is declared as "priority" group, meaning that the layouting algorithm will try to expand
--    it first when things do not fit onto one line. If there are multiple arguments, they will each be attempted to
--    expand, individually and in reverse order (last argument first).
--    This allows the last argument to be multi-line without forcing the
--    preceding arguments to be multiline. This also allows other arguments to be multi-line as long
--    all remaining arguments fit onto a single line together
-- 3. Callers may inject `pre` and `post` tokens (mostly newlines) into the inside of the group.
--    This means that callers can say "try to be compact first, but if more than the last argument does not fit onto the line,
--    then start on a new line instead".
prettyApp :: Bool -> Doc -> Bool -> Expression -> Expression -> Doc
prettyApp indentFunction pre hasPost f a =
  let -- Walk the function call chain
      absorbApp :: Expression -> Doc
      -- This is very hacky, but selections shouldn't be in a priority group,
      -- because if they get expanded before anything else,
      -- only the `.`-and-after part gets to a new line, which looks very odd
      absorbApp (Application f' a'@(Term Selection{})) = group' Transparent (absorbApp f') <> line <> nest (group' RegularG $ absorbInner a')
      -- If two consecutive arguments are lists, treat them specially: Don't priority expand, and also
      -- if one does not fit onto the line then put both on a new line each.
      -- Note that this does not handle the case where the two last arguments are lists, as the last argument
      -- is handled elsewhere and cannot be pattern-matched here.
      absorbApp (Application (Application f' l1@(Term List{})) l2@(Term List{})) =
        group' Transparent (group' Transparent (absorbApp f') <> nest (group' RegularG $ line <> group (absorbInner l1) <> line <> group (absorbInner l2)))
      absorbApp (Application f' a') = group' Transparent (absorbApp f') <> line <> nest (group' Priority $ absorbInner a')
      -- First argument
      absorbApp expr
        | indentFunction && null comment' = group' RegularG $ line' <> pretty expr
        | otherwise = pretty expr

      -- Render the inner arguments of a function call
      absorbInner :: Expression -> Doc
      -- If lists have only simple items, try to render them single-line instead of expanding
      -- Uses renderList with `line` separator instead of `hardline`
      absorbInner (Term (List paropen items parclose))
        | length (unItems items) <= 6 && all (isSimple . Term) items =
            renderList line paropen items parclose
      absorbInner expr = pretty expr

      -- Render the last argument of a function call
      absorbLast :: Expression -> Doc
      absorbLast (Term t)
        | isAbsorbable t =
            group' Priority $ nest $ prettyTerm t
      -- Special case: Absorb parenthesized function declaration with absorbable body
      absorbLast
        ( Term
            ( Parenthesized
                open
                (Abstraction (IDParameter name) colon (Term body))
                close
              )
          )
          | isAbsorbableTerm body && not (any @[] hasTrivia [open, name, colon]) =
              group' Priority $
                nest $
                  pretty open
                    <> pretty name
                    <> pretty colon
                    <> hardspace
                    <> prettyTermWide body
                    <> pretty close
      -- Special case: Absorb parenthesized function application with absorbable body
      absorbLast
        ( Term
            ( Parenthesized
                open
                (Application (Term (Token ident@Ann{value = fn@(Identifier _)})) (Term body))
                close
              )
          )
          | isAbsorbableTerm body && not (any @[] hasTrivia [open, ident, close]) =
              group' Priority $
                nest $
                  pretty open
                    <> pretty fn
                    <> hardspace
                    <> prettyTermWide body
                    <> pretty close
      absorbLast (Term (Parenthesized open expr close)) =
        absorbParen open expr close
      absorbLast arg = group' RegularG $ nest $ pretty arg

      -- Extract comment before the first function and move it out, to prevent functions being force-expanded.
      -- Language annotations must stay attached to their token.
      (fWithoutComment, comment') =
        mapFirstToken'
          (hoistNonAnnotationTrivia . moveTrailingCommentUp)
          f
        where
          hoistNonAnnotationTrivia a'@Ann{preTrivia} =
            let (annots, hoisted) = Seq.partition isLangAnnotation preTrivia
            in (a'{preTrivia = annots}, hoisted)

      -- renderSimple will take a document to render, and call one of two callbacks depending on whether
      -- it can take a simplified layout (with removed line breaks) or not.
      renderSimple :: Doc -> (Doc -> Doc) -> (Doc -> Doc) -> Doc
      renderSimple toRender renderIfSimple renderOtherwise =
        let renderedF = pre <> group' Transparent toRender
            renderedFUnexpanded = unexpandSpacing' Nothing renderedF
        in if isSimple (Application f a) && isJust renderedFUnexpanded
             then renderIfSimple (fromJust renderedFUnexpanded)
             else renderOtherwise renderedF

      post = if hasPost then line' else mempty
  in pretty comment'
       <> case (fWithoutComment, a) of
         -- When the two last arguments are lists, render these specially (same as above)
         -- Also no need to wrap in renderSimple here, because we know that these kinds of arguments
         -- are never "simple" by definition.
         (Application fWithoutCommandAndWithoutArg l1@(Term List{}), l2@(Term List{})) ->
           group' RegularG $
             (pre <> group' Transparent (absorbApp fWithoutCommandAndWithoutArg))
               <> line
               <> nest (group (absorbInner l1))
               <> line
               <> nest (group (absorbInner l2))
               <> post
         _ ->
           renderSimple
             (absorbApp fWithoutComment)
             (\fRendered -> group' RegularG $ fRendered <> hardspace <> absorbLast a)
             (\fRendered -> group' RegularG $ fRendered <> line <> absorbLast a <> post)
       <> (if hasPost && not (null comment') then hardline else mempty)

prettyOp :: Bool -> Expression -> Leaf -> Doc
prettyOp forceFirstTermWide operation op =
  let -- Walk the operation tree and put a list of things on the same level.
      -- We still need to keep the operators around because they might have comments attached to them.
      -- An operator is put together with its succeeding expression. Only the first operand has none.
      flatten :: Maybe Leaf -> Expression -> [(Maybe Leaf, Expression)]
      flatten opL (Operation a opR b) | opR == op = flatten opL a ++ flatten (Just opR) b
      flatten opL x = [(opL, x)]

      sep
        | isPipe op, _ : _ <- drop 3 (flatten Nothing operation) = hardline
        | isPipe op, hasLineBreak operation = hardline
        | otherwise = line

      -- Called on every operand except the first one (a.k.a. RHS)
      absorbOperation :: Expression -> Doc
      absorbOperation (Term t) | isAbsorbable t = hardspace <> pretty t
      -- Force nested operations to start on a new line
      absorbOperation x@(Operation{}) = group' RegularG $ line <> pretty x
      -- Force applications to start on a new line if more than the last argument is multiline
      absorbOperation (Application f a) = group $ hardspace <> prettyApp False line False f a
      absorbOperation x = hardspace <> pretty x

      prettyOperation :: (Maybe Leaf, Expression) -> Doc
      -- First element
      prettyOperation (Nothing, Term t) | isAbsorbableTerm t && forceFirstTermWide = prettyTermWide t
      prettyOperation (Nothing, expr) = pretty expr
      -- The others
      prettyOperation (Just op', expr) =
        sep <> pretty (moveTrailingCommentUp op') <> nest (absorbOperation expr)
  in group' RegularG $
       (concatMap prettyOperation . flatten Nothing) operation
  where
    isPipe (Ann{value = TPipeForward}) = True
    isPipe (Ann{value = TPipeBackward}) = True
    isPipe _ = False
    -- Only check breaks between operands
    hasLineBreak (Operation left op' right)
      | op' == op =
          lastTokenLine left /= firstTokenLine right
            || hasLineBreak left
            || hasLineBreak right
    hasLineBreak _ = False

prettyWith :: Bool -> Expression -> Doc
-- absorb the body
prettyWith True (With with expr0 semicolon (Term expr1)) =
  group' RegularG $
    line'
      <> pretty with
      <> hardspace
      <> nest (group expr0)
      <> pretty semicolon
      -- Force-expand attrsets
      <> hardspace
      <> group' Priority (prettyTermWide expr1)
-- Normal case
prettyWith _ (With with expr0 semicolon expr1) =
  group
    ( pretty with
        <> hardspace
        <> nest (group expr0)
        <> pretty semicolon
    )
    <> line
    <> pretty expr1
prettyWith _ _ = error "unreachable"

-- Check if a set of parameter attributes is simple enough to fit on one line:
-- braces must be on the same source line, and up to 2 attrs without defaults,
-- with an optional ellipsis.
canFlattenAttrs :: Ann a -> [ParamAttr] -> Ann b -> Bool
canFlattenAttrs bopen attrs bclose
  | sourceLine bopen /= sourceLine bclose = False -- If the braces are on different lines, keep them like that
  | hasTrivia bclose = False
  | any paramHasTrivia attrs = False
  | otherwise = case attrs of
      [] -> True
      [ParamEllipsis _] -> True
      -- Attributes must be without default
      [ParamAttr _ Nothing _] -> True
      [ParamAttr _ Nothing _, ParamEllipsis _] -> True
      [ParamAttr _ Nothing _, ParamAttr _ Nothing _] -> True
      [ParamAttr _ Nothing _, ParamAttr _ Nothing _, ParamEllipsis _] -> True
      _ -> False
  where
    paramHasTrivia (ParamAttr name _ comma) = hasTrivia name || maybe False hasTrivia comma
    paramHasTrivia (ParamEllipsis dots) = hasTrivia dots

isAbsorbableExpr :: Expression -> Bool
isAbsorbableExpr expr = case expr of
  (Term t) | isAbsorbableTerm t -> True
  (With _ _ _ (Term t)) | isAbsorbableTerm t -> True
  -- Absorb function declarations but only those with simple parameter(s)
  (Abstraction (IDParameter _) _ (Term t)) | isAbsorbable t -> True
  (Abstraction (IDParameter _) _ body@(Abstraction{})) -> isAbsorbableExpr body
  -- Absorb function declarations with attribute set parameters if the attribute set is simple enough, and the body is absorbable.
  -- Parameters with a context identifier are never absorbed.
  (Abstraction (SetParameter Nothing bopen attrs bclose Nothing) colon body)
    | canFlattenAttrs bopen attrs bclose,
      not (hasPreTrivia bopen), -- Comments on the opening brace force a line break, preventing absorption
      isNothing (trailComment bopen),
      sourceLine colon == firstTokenLine body -> -- If the colon and body are on different lines, keep them like that
        isAbsorbableExpr body
  _ -> False

isAbsorbable :: Term -> Bool
-- Multi-line indented string
isAbsorbable (IndentedString _ Ann{value = _ : _ : _}) = True
isAbsorbable (Path _) = False
-- Non-empty sets and lists
isAbsorbable (Set _ _ (Items (_ : _)) _) = True
isAbsorbable (List _ (Items (_ : _)) _) = True
-- Empty sets and lists if they have a line break
-- https://github.com/NixOS/nixfmt/issues/253
isAbsorbable (Set _ (Ann{sourceLine = line1}) (Items []) (Ann{sourceLine = line2}))
  | line1 /= line2 = True
isAbsorbable (List (Ann{sourceLine = line1}) (Items []) (Ann{sourceLine = line2}))
  | line1 /= line2 = True
-- Lists/sets with only comments are absorbable (https://github.com/NixOS/nixfmt/issues/362)
isAbsorbable (List paropen items _)
  | hasTrivia paropen || hasOnlyComments items = True
isAbsorbable (Set _ paropen items _)
  | hasTrivia paropen || hasOnlyComments items = True
-- Parenthesized expressions with comments on the inner term are not absorbable,
-- except for language annotations (/* lua */, etc.) which can stay compact.
isAbsorbable (Parenthesized (LoneAnn _) (Term t) _) =
  matchFirstToken (all isLangAnnotation . preTrivia) t && isAbsorbable t
isAbsorbable _ = False

isAbsorbableTerm :: Term -> Bool
isAbsorbableTerm = isAbsorbable

absorbParen :: Ann Token -> Expression -> Ann Token -> Doc
absorbParen open@Ann{trailComment = post'} expr close@Ann{preTrivia = pre''} =
  group' Priority $
    nest $
      pretty (open{trailComment = Nothing})
        -- Move any trailing comments on the opening parenthesis down into the body
        <> surroundWith
          line'
          ( group' RegularG $
              nest $
                pretty
                  ( mapFirstToken
                      (prependTrivia (maybe Seq.empty (Seq.singleton . toLineComment) post'))
                      expr
                  )
                  -- Move any leading comments on the closing parenthesis up into the nest
                  <> pretty pre''
          )
        <> pretty (close{preTrivia = []})

-- Note that unlike for absorbable terms which can be force-absorbed, some expressions
-- may turn out to not be absorbable. In that case, they should start with a line' so that
-- they properly start on the next line if necessary.
absorbExpr :: Bool -> Expression -> Doc
absorbExpr True (Term t) | isAbsorbableTerm t = prettyTermWide t
absorbExpr False (Term t) | isAbsorbableTerm t = prettyTerm t
-- With expression with absorbable body: Treat as absorbable term
absorbExpr _ expr@(With _ _ _ (Term t)) | isAbsorbableTerm t = prettyWith True expr
absorbExpr _ expr = pretty expr

-- Render the RHS value of an assignment or function parameter default value
absorbRHS :: Expression -> Doc
absorbRHS expr = case expr of
  -- Exception to the case below: Don't force-expand attrsets if they only contain a single inherit statement
  (Term (Set _ _ binders _))
    | case unItems binders of [Item (Inherit{})] -> True; _ -> False ->
        nest $ hardspace <> group (absorbExpr False expr)
  -- Absorbable expression. Always start on the same line, and force-expand attrsets
  _ | isAbsorbableExpr expr -> nest $ hardspace <> group (absorbExpr True expr)
  -- Parenthesized expression. Same thing as the special case for parenthesized last argument in function calls.
  (Term (Parenthesized open expr' close)) -> nest $ hardspace <> absorbParen open expr' close
  -- Not all strings are absorbable, but in this case we always want to keep them attached.
  -- Because there's nothing to gain from having them start on a new line.
  (Term (SimpleString _)) -> nest $ hardspace <> group expr
  (Term (IndentedString _ _)) -> nest $ hardspace <> group expr
  -- Same for path
  (Term (Path _)) -> nest $ hardspace <> group expr
  -- Non-absorbable term
  -- If it is multi-line, force it to start on a new line with indentation
  (Term _) -> nest $ group' RegularG (line <> pretty expr)
  -- Function call
  -- Absorb if all arguments except the last fit into the line, start on new line otherwise
  (Application f a) -> nest $ prettyApp False line False f a
  (With{}) -> nest $ group' RegularG $ line <> pretty expr
  -- Special case `//` and `++` and `+` operations to be more compact in some cases
  -- The following code assumes all of these operators are parsed with right-handed associativity
  -- (even though in Nix, addition technically is considered left-associative)
  -- Case 1: LHS is absorbable term, unindent concatenations
  -- https://github.com/NixOS/nixfmt/issues/228
  (Operation (Term t) op@(Ann{value}) _)
    | isAbsorbableTerm t
        && matchFirstToken (not . hasPreTrivia) t
        && isUpdateConcatPlus value ->
        hardspace <> prettyOp True expr op
  -- Case 2: LHS fits onto first line, RHS is an absorbable term
  (Operation l (LoneAnn op) (Term t))
    | isAbsorbable t && isUpdateConcatPlus op ->
        nest $ group' RegularG $ line <> pretty l <> line <> group' Transparent (pretty op <> hardspace <> group' Priority (prettyTermWide t))
  -- Everything else:
  -- If it fits on one line, it fits
  -- If it fits on one line but with a newline after the `=`, it fits (including semicolon)
  -- Otherwise, start on new line, expand fully (including the semicolon)
  _ -> nest $ line <> group expr
  where
    isUpdateConcatPlus TUpdate = True
    isUpdateConcatPlus TConcat = True
    isUpdateConcatPlus TPlus = True
    isUpdateConcatPlus _ = False

instance Pretty Expression where
  pretty (Term t) = pretty t
  pretty with@(With{}) = prettyWith False with
  -- Let bindings are always fully expanded (no single-line form)
  -- We also take the comments around the `in` (trailing, leading and detached binder comments)
  -- and move them down to the first token of the body
  pretty (Let let_ binders Ann{preTrivia, value = in_, trailComment} expr) =
    letPart <> hardline <> inPart
    where
      -- Convert the TrailingComment to a Trivium, if present
      convertTrailing Nothing = []
      convertTrailing (Just (TrailingComment t)) = [LineComment (" " <> t)]

      -- Move trailing comment on `in` and any leading trivia into the body's
      -- first token preTrivia, so that subsequent passes see the same structure.
      expr' =
        mapFirstToken
          (prependTrivia (preTrivia <> convertTrailing trailComment))
          expr

      letPart = group $ pretty let_ <> hardline <> letBody
      letBody = nest $ renderItems hardline binders
      inPart =
        group $
          pretty in_
            <> hardline
            <> pretty expr'
  pretty (Assert assert cond semicolon expr) =
    group $
      -- Render the assert as if it is was just a function (literally)
      uncurry (prettyApp False mempty False) (insertIntoApp (Term $ Token assert) cond)
        <> pretty semicolon
        <> hardline
        <> pretty expr
    where
      -- Add something to the left of a function application
      -- We need to walk down the arguments here because applications are left-associative.
      insertIntoApp :: Expression -> Expression -> (Expression, Expression)
      insertIntoApp insert (Application f a) = (uncurry Application $ insertIntoApp insert f, a)
      insertIntoApp insert other = (insert, other)
  pretty expr@(If{}) =
    -- If the first `if` or any `else` has a trailing comment, move it up.
    -- However, don't any subsequent `if` (`else if`). We could do that, but that
    -- would require taking care of edge cases which are not worth handling.
    group' RegularG $ prettyIf line $ mapFirstToken moveTrailingCommentUp expr
    where
      -- Recurse to absorb nested "else if" chains
      prettyIf :: Doc -> Expression -> Doc
      prettyIf sep (If if_ cond then_ expr0 else_ expr1) =
        -- `if cond then` if it fits on one line, otherwise `if\n  cond\nthen` (with cond indented)
        group (pretty if_ <> line <> nest (pretty cond) <> line <> pretty then_)
          <> surroundWith sep (nest $ group expr0)
          -- Using hardline here is okay because it will only apply to nested ifs, which should not be inline anyways.
          <> pretty (moveTrailingCommentUp else_)
          <> hardspace
          <> prettyIf hardline expr1
      prettyIf _ x =
        line <> nest (group x)

  -- Simple parameter
  pretty (Abstraction (IDParameter param) colon body) =
    group' RegularG $ line' <> pretty param <> pretty colon <> absorbAbs 1 body
    where
      absorbAbs :: Int -> Expression -> Doc
      -- If there are multiple ID parameters to that function, treat them all at once
      absorbAbs depth (Abstraction (IDParameter param0) colon0 body0) =
        hardspace <> pretty param0 <> pretty colon0 <> absorbAbs (depth + 1) body0
      absorbAbs _ expr | isAbsorbableExpr expr = hardspace <> group' Priority (absorbExpr False expr)
      -- Force the content onto a new line when it is not absorbable and there are more than two arguments
      absorbAbs depth x =
        (if depth <= 2 then line else hardline) <> pretty x

  -- Set parameter without context identifier: absorb if flattenable and on
  -- the same line, force multiline otherwise
  pretty (Abstraction param@(SetParameter Nothing bopen attrs bclose Nothing) colon body)
    | canFlattenAttrs bopen attrs bclose,
      sourceLine colon == firstTokenLine body,
      isAbsorbableExpr body =
        pretty param <> pretty colon <> hardspace <> group' Priority (pretty body)
    | sourceLine colon /= firstTokenLine body =
        pretty param <> pretty colon <> hardline <> pretty body
  -- Attrset parameter with absorbable body
  pretty (Abstraction param colon (Term t))
    | isAbsorbable t =
        pretty param <> pretty colon <> line <> group (prettyTermWide t)
  pretty (Abstraction param colon body) =
    pretty param <> pretty colon <> line <> pretty body
  pretty (Application f a) =
    prettyApp False mempty False f a
  -- not chainable binary operators: <, >, <=, >=, ==, !=
  pretty (Operation a op@Ann{value = op'} b)
    | op' == TLess || op' == TGreater || op' == TLessEqual || op' == TGreaterEqual || op' == TEqual || op' == TUnequal =
        pretty a <> softline <> pretty op <> hardspace <> pretty b
  -- all other operators
  pretty operation@(Operation _ op _) = prettyOp False operation op
  pretty (MemberCheck expr presenceChecks) =
    group $
      pretty expr
        <> nest (foldMap prettyPresenceCheck presenceChecks)
    where
      prettyPresenceCheck (qmark, sel) = line <> pretty (moveTrailingCommentUp qmark) <> hardspace <> hcat sel
  pretty (Negation minus expr) =
    pretty minus <> pretty expr
  pretty (Inversion bang expr) =
    pretty bang <> pretty expr

instance (Pretty a) => Pretty (Whole a) where
  pretty (Whole x finalTrivia) =
    group $ pretty x <> pretty finalTrivia

instance Pretty Token where
  pretty = text . tokenText

isSimpleSelector :: Selector -> Bool
isSimpleSelector (Selector _ (IDSelector _)) = True
isSimpleSelector _ = False

isSimple :: Expression -> Bool
isSimple (Term (SimpleString (LoneAnn _))) = True
isSimple (Term (IndentedString _ (LoneAnn _))) = True
isSimple (Term (Path (LoneAnn _))) = True
isSimple (Term (Token (LoneAnn (Identifier _)))) = True
isSimple (Term (Token (LoneAnn (Integer _)))) = True
isSimple (Term (Token (LoneAnn (Float _)))) = True
isSimple (Term (Token (LoneAnn (EnvPath _)))) = True
isSimple (Term (Selection t selectors def)) =
  isSimple (Term t) && all isSimpleSelector selectors && isNothing def
isSimple (Term (Parenthesized (LoneAnn _) e (LoneAnn _))) = isSimple e
-- Function applications of simple terms are simple up to two arguments
isSimple (Application (Application (Application _ _) _) _) = False
isSimple (Application f a) = isSimple f && isSimple a
isSimple _ = False

-- STRINGS

instance Pretty StringPart where
  pretty (TextPart t) = text t
  -- Absorb terms
  -- This is exceedingly rare (why would one do this anyways?); one instance in the entire Nixpkgs
  pretty (Interpolation (Whole (Term t) []))
    | isAbsorbable t =
        group $ text "${" <> prettyTerm t <> text "}"
  -- For "simple" interpolations (see isSimple, but mostly just identifiers),
  -- force onto one line, regardless of length
  pretty (Interpolation (Whole expr []))
    | isSimple expr =
        text "${" <> fromMaybe (pretty expr) (unexpandSpacing' Nothing (pretty expr)) <> text "}"
  -- For interpolations, we try to render the content, to see how long it will be.
  -- If the interpolation is single-line and shorter than 30 characters, we force it
  -- onto that line, even if this would make it go over the line limit.
  pretty (Interpolation whole) =
    group $ text "${" <> inner <> text "}"
    where
      whole' = pretty whole
      inner =
        fromMaybe
          -- default
          (surroundWith line' $ nest whole')
          -- force on one line if possible
          (unexpandSpacing' (Just 30) whole')

instance Pretty [StringPart] where
  -- When the interpolation is the only thing on the string line (ignoring leading whitespace),
  -- then absorb the content (i.e. don't surround with line').
  -- Only do this when there are no comments
  pretty [Interpolation (Whole expr [])] = pretty @[_] [TextPart "", Interpolation (Whole expr [])]
  pretty [TextPart pre, Interpolation (Whole expr [])]
    | isSpaces pre =
        text pre <> offset (textWidth pre) (group $ text "${" <> nest inner <> text "}")
    where
      -- Code copied over from parentheses. Could be factored out into a common function one day
      inner = case expr of
        -- Start on the same line for these
        _ | isAbsorbableExpr expr -> group $ absorbExpr False expr
        -- Parenthesized application
        (Application f a) -> prettyApp True mempty True f a
        -- Same thing for selections
        (Term (Selection t _ _)) | isAbsorbable t -> line' <> group expr <> line'
        (Term (Selection{})) -> group expr <> line'
        -- Start on a new line for the others
        _ -> line' <> group expr <> line'

  -- Fallback case: there are some comments around it. Always surround with line' then
  pretty [Interpolation expr] =
    group $ text "${" <> surroundWith line' (nest expr) <> text "}"
  -- If we split a string line over multiple code lines due to large
  -- interpolations, make sure to indent based on the indentation of the line
  -- in the string.
  pretty (TextPart t : parts) =
    text t <> offset indentation (hcat parts)
    where
      indentation = textWidth $ Text.takeWhile isSpace t
  pretty parts = hcat parts

prettySimpleString :: [[StringPart]] -> Doc
prettySimpleString parts =
  group $
    text "\""
      -- Use literal \n here instead of `newline`, as the latter
      -- would cause multiline-string-style indentation which we do not want
      <> sepBy (text "\n") (map pretty parts)
      <> text "\""

-- | Render an indented string. If a disabled region cuts through it (@cut@
-- holds the stripped indentation), all lines keep their original columns;
-- interpolated code is still formatted normally.
prettyIndentedString :: Maybe Text -> [[StringPart]] -> Doc
prettyIndentedString cut parts =
  group $
    text "''"
      -- Usually the `''` is followed by a potential line break.
      -- However, for single-line strings it should be omitted, because often times a line break will
      -- not reduce the indentation at all
      <> (case parts of _ : _ : _ -> line'; _ -> mempty)
      <> nest (sepBy newline $ map prettyLine parts)
      <> text "''"
  where
    -- The nest above does not indent the raw lines (RawText renders as-is), but
    -- keeps the indentation state consistent for interpolations and what follows.
    prettyLine :: [StringPart] -> Doc
    prettyLine = maybe pretty rawLine cut

    -- Reproduce a line at its original columns: emit the leading whitespace
    -- (stripped indentation included) as raw text and delegate the rest to the
    -- regular rendering, with the offsets reinstated for interpolated code.
    rawLine :: Text -> [StringPart] -> Doc
    rawLine _ [] = mempty
    rawLine ind (TextPart t : rest) =
      let (ws, content) = Text.span isSpace t
      in rawText (ind <> ws) <> offset (textWidth ws) (pretty (TextPart content : rest))
    rawLine ind lineParts = rawText ind <> pretty lineParts
