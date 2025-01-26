-- | The expanded program of part 1 and the values it computes.
--
-- "Glados.Lisp.Expand" turns a datum into 'Core', checking every special form first, as Chez
-- Scheme expands a whole top-level form before running it. Pairs, non-empty strings and
-- procedures carry an identity, so that @eq?@ compares them as objects, as Chez does.
module Glados.Lisp.Core
  ( Core (..),
    CallSite (..),
    Clause (..),
    Body (..),
    Definition (..),
    DefinitionKind (..),
    Binding (..),
    LambdaSite (..),
    Lambda (..),
    Params (..),
    Arity (..),
    Value (..),
    Procedure (..),
    Env,
    Identity,
    paramsArity,
    accepts,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Glados.Lisp.Datum (Datum)

-- | Allocation number of a pair, a string or a procedure, unique within a run.
type Identity = Int

-- | Local variables. Globals live in the machine.
type Env = Map String Binding

-- | A local variable holds its value, or, for an internal definition that a procedure reads
-- before the body has run it, a cell of the machine's store.
data Binding = Direct Value | Cell !Int

data Core
  = Const !Value
  | Global !String
  | Local !String
  | -- | A body's variable read before its definition has run: always an error.
    Undefined !String
  | If !Core !Core !(Maybe Core)
  | Lam !LambdaSite
  | App !CallSite !Core ![Core]
  | DefineGlobal !String !Core
  | Let ![(String, Core)] !Body
  | NamedLet !String !LambdaSite ![Core]
  | Seq !(NonEmpty Core)
  | And ![Core]
  | Or ![Core]
  | Cond ![Clause]

-- | How Chez words a wrong number of arguments: when the expander knows the procedure called
-- (a builtin by its name, a lambda, a local bound to one), the error quotes the call;
-- otherwise it names the procedure.
data CallSite = Known !Datum | Unknown

data Clause
  = Test !Core ![Core]
  | Arrow !Core !Core
  | Else !(NonEmpty Core)

-- | Internal definitions, run in order before the expressions (letrec* semantics).
data Body = Body ![Definition] !(NonEmpty Core)

data Definition = Definition !String !DefinitionKind !Core

-- | How an internal definition binds its variable. Procedures are bound all at once, before
-- the body runs, closing over each other. Another value is a cell when a procedure of the
-- definitions reads it, since that procedure may run before or after the value exists;
-- otherwise the value is bound directly once computed.
data DefinitionKind = Procedural | Celled | Plain

-- | A lambda expression. One without free local variables is a constant: every evaluation
-- gives the same procedure, as Chez allocates such closures once.
data LambdaSite = LambdaSite !(Maybe Identity) !Lambda

data Lambda = Lambda
  { -- | The name Chez gives the procedure: the variable bound to it.
    lambdaName :: !(Maybe String),
    lambdaParams :: !Params,
    lambdaBody :: !Body
  }

-- | Required parameters, then the name of the list of the others, if any.
data Params = Params ![String] !(Maybe String)

-- | The least number of arguments, and the most when there is a limit.
data Arity = Arity !Int !(Maybe Int)

data Value
  = Int !Integer
  | Bool !Bool
  | Symbol !String
  | Str !Identity !String
  | Nil
  | Pair !Identity Value Value
  | Procedure !Procedure
  | Void

data Procedure
  = Builtin !String !Arity
  | -- | The environment stays lazy: a named @let@ and internal definitions close over it.
    Closure !Identity !Lambda Env

paramsArity :: Params -> Arity
paramsArity (Params required rest) = Arity (length required) (maybe (Just (length required)) (const Nothing) rest)

accepts :: Arity -> Int -> Bool
accepts (Arity least most) count = count >= least && maybe True (count <=) most
