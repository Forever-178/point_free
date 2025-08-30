import LambdaParser (Expr, Var, parser)
import LambdaParser qualified as L (Expr (..))

splitLambdaParm :: Expr -> Expr
splitLambdaParm (L.Lambda args expr) =
  foldr
    (\arg exp -> L.Lambda [arg] exp)
    expr
    args

data Combinator
  = Apply Combinator Combinator
  | Variable Var
  | Id
  | Flip
  | Pipe
  | Const
  | Pipe2

instance Show Combinator where
  show :: Combinator -> String
  show (Variable a) = a
  show (Apply func parm@(Apply _ _)) = show func ++ " " ++ "(" ++ show parm ++ ")"
  show (Apply func parm) = show func ++ " " ++ show parm
  show Id = "Id"
  show Flip = "Flip"
  show Pipe = "Pipe"
  show Const = "Const"
  show Pipe2 = "Pipe2"

isFreeVariable :: Var -> Expr -> Bool
isFreeVariable var (L.Variable var2) = var == var2
isFreeVariable var (L.Apply expr1 expr2) = isFreeVariable var expr1 || isFreeVariable var expr2
isFreeVariable var (L.Lambda parmList expr) = notElem var parmList && isFreeVariable var expr

list2apply :: [Combinator] -> Combinator
list2apply = foldl1 Apply

combinator2Lambda :: Combinator -> Expr
combinator2Lambda (Apply c1 c2) = L.Apply (combinator2Lambda c1) (combinator2Lambda c2)
combinator2Lambda (Variable var) = L.Variable var
combinator2Lambda var = L.Variable (show var)

convertLambda :: Expr -> Expr
convertLambda x = combinator2Lambda (convert2PointFree x)

convert2PointFree :: Expr -> Combinator
-- T[V] = V
convert2PointFree (L.Variable var)
  | var == "Id" = Id
  | var == "Flip" = Flip
  | var == "Pipe" = Pipe
  | var == "Const" = Const
  | var == "Pipe2" = Pipe2
  | otherwise = Variable var
-- T[E1 E2] = (T[E1] T[E2])
convert2PointFree (L.Apply expr1 expr2) = Apply (convert2PointFree expr1) (convert2PointFree expr2)
-- T[λx.x] = > I
convert2PointFree (L.Lambda [x] (L.Variable y)) =
  if x == y then Id else Variable y
convert2PointFree (L.Lambda [x] expr@(L.Apply expr1 expr2))
  -- T[λx.E] => (K T[E]) （如果x在E中不是自由的）
  -- 对应子结果 T[λx.(E1 E2)] => (K T[E1 E2])
  | not x_is_free_in_left && not x_is_free_in_right = Apply Const (convert2PointFree expr)
  -- T[λx.(E x)] => T[E]（如果x在E中不是自由的）
  | not x_is_free_in_left && expr2 == L.Variable x = convert2PointFree expr1
  -- T[λx.(E1 E2)] => (C T[λx.E1] E2)（如果x在E1中是自由的，但在E2中不是自由的）
  | x_is_free_in_left && not x_is_free_in_right = list2apply [Flip, convert2PointFree (L.Lambda [x] expr1), convert2PointFree expr2]
  -- T[λx.(E1 E2)] => (B E1 T[λx.E2])（如果x在E2中是自由的，但在E1中不是自由的）
  -- 注意，B组合子与我们的Pipe不同 B = \f g x -> f (g x), Pipe = \f g x -> g (f x)
  -- 因此新的规则如下
  -- T[λx.(E1 E2)] => (Pipe T[λx.E2] E1)（如果x在E2中是自由的，但在E1中不是自由的）
  | not x_is_free_in_left && x_is_free_in_right = list2apply [Pipe, convert2PointFree (L.Lambda [x] expr2), convert2PointFree expr1]
  -- T[λx.(E1 E2)] => (S T[λx.E1] T[λx.E2])（如果x在E1和E2二者中是自由的）
  -- 由于我们没有S组合子，使用Pipe2作为替代
  -- T[λx.(E1 E2)] => pipe2 T[λx.E1] T[λx.E2] I <=> pipe2 I T[λx.E2] T[λx.E1]
  -- NOTE: 这里也可以是 otherwise = list2apply [Pipe2, convert2PointFree (L.Lambda [x] expr1), convert2PointFree (L.Lambda [x] expr2), Id]
  | otherwise = list2apply [Pipe2, Id, convert2PointFree (L.Lambda [x] expr2), convert2PointFree (L.Lambda [x] expr1)]
  where
    x_is_free_in_left = isFreeVariable x expr1
    x_is_free_in_right = isFreeVariable x expr2
convert2PointFree (L.Lambda [x] expr1@(L.Lambda [y] expr2))
  -- T[λx.λy.E] => T[λx.T[λy.E]]（如果x在E中是自由的）
  | isFreeVariable x expr2 =
      convert2PointFree (L.Lambda [x] (convertLambda (L.Lambda [y] (convertLambda expr2))))
  -- T[λx.E] => (K T[E]) （如果x在E中不是自由的）
  -- 对应子结果 T[λx.λy.E] => (K T[λy.E])
  | otherwise = Apply Const (convert2PointFree expr1)
convert2PointFree _ = undefined

convert lambda_string =
  case lambda_expr of
    Left err -> show err
    Right expr -> show (convert2PointFree (splitLambdaParm expr))
  where
    lambda_expr = parser "" lambda_string
