-- ============================================================
--  RoboLang.hs
--  Abstract Syntax, Show Instances, and Example Programs
--
--  RoboLang is a domain-specific language for programming robots.
--  Three families of programs can be expressed:
--    1. Navigation programs   (geometric paths, timed movement)
--    2. Sensor-reactive programs (obstacle avoidance, line-following)
--    3. Manipulation programs (arm + gripper pick-and-place tasks)
-- ============================================================

module RoboLang where

import Data.List (intercalate)


-- ============================================================
--  Abstract Syntax
-- ============================================================

-- | A program is an ordered sequence of statements.
type Program = [Stmt]

-- | Variable / procedure identifiers.
type Ident = String


-- ----------------------------------------------------------
--  Arithmetic Expressions
-- ----------------------------------------------------------

data Expr
  = Num Double        -- numeric literal, e.g. 100  or  3.14
  | Var Ident         -- variable reference, e.g. dist
  | Add Expr Expr     -- e1 + e2
  | Sub Expr Expr     -- e1 - e2
  | Mul Expr Expr     -- e1 * e2
  | Div Expr Expr     -- e1 / e2
  | Neg Expr          -- unary negation  -e
  deriving (Eq)


-- ----------------------------------------------------------
--  Relational Operators
-- ----------------------------------------------------------

data RelOp
  = Lt     -- <
  | Gt     -- >
  | Equal  -- ==
  | NotEq  -- !=
  | LEq    -- <=
  | GEq    -- >=
  deriving (Eq)


-- ----------------------------------------------------------
--  Boolean Expressions
-- ----------------------------------------------------------

data BoolExpr
  = BTrue                       -- true
  | BFalse                      -- false
  | Not   BoolExpr              -- not b
  | And   BoolExpr BoolExpr     -- b1 and b2
  | Or    BoolExpr BoolExpr     -- b1 or  b2
  | Rel   RelOp Expr Expr       -- e1 <relop> e2
  deriving (Eq)


-- ----------------------------------------------------------
--  Turn Direction
-- ----------------------------------------------------------

data Direction
  = TurnLeft    -- left
  | TurnRight   -- right
  deriving (Eq)


-- ----------------------------------------------------------
--  Sensor Types
-- ----------------------------------------------------------

data SensorType
  = DistanceSensor  -- ultrasonic / IR distance (cm)
  | ColorSensor     -- reflected colour / light intensity
  | TouchSensor     -- binary bump/touch switch
  deriving (Eq)


-- ----------------------------------------------------------
--  Statements
-- ----------------------------------------------------------

data Stmt
  -- Movement
  = Forward    Expr                    -- forward <expr> units
  | Backward   Expr                    -- backward <expr> units
  | Turn       Direction Expr          -- turn left/right <expr> degrees
  | Stop                               -- stop

  -- Hardware actuators
  | SetSpeed   Expr                    -- set speed <expr>
  | SetArm     Expr                    -- set arm <expr>   (angle in degrees)
  | OpenGripper                        -- open gripper
  | CloseGripper                       -- close gripper

  -- Sensors
  | ReadSensor Ident SensorType        -- <var> = read <sensor>

  -- Variables
  | Assign     Ident Expr              -- <var> = <expr>

  -- Control flow
  | If         BoolExpr [Stmt] [Stmt]  -- if <cond> then { } else { }
  | While      BoolExpr [Stmt]         -- while <cond> { }
  | Repeat     Expr [Stmt]             -- repeat <n> times { }

  -- Procedures
  | ProcDef    Ident [Ident] [Stmt]    -- procedure <name>(<params>) { }
  | ProcCall   Ident [Expr]            -- call <name>(<args>)
  deriving (Eq)


-- ============================================================
--  Show Instances  (pretty-print back to concrete syntax)
-- ============================================================

-- | Pretty-print a whole program.
showProgram :: Program -> String
showProgram = unlines . map show


-- ---- Expr --------------------------------------------------

instance Show Expr where
  show (Num n)
    | n == fromIntegral (round n :: Int) = show (round n :: Int)
    | otherwise                          = show n
  show (Var x)   = x
  show (Neg e)   = "(-" ++ show e ++ ")"
  show (Add a b) = "(" ++ show a ++ " + " ++ show b ++ ")"
  show (Sub a b) = "(" ++ show a ++ " - " ++ show b ++ ")"
  show (Mul a b) = "(" ++ show a ++ " * " ++ show b ++ ")"
  show (Div a b) = "(" ++ show a ++ " / " ++ show b ++ ")"


-- ---- RelOp -------------------------------------------------

instance Show RelOp where
  show Lt     = "<"
  show Gt     = ">"
  show Equal  = "=="
  show NotEq  = "!="
  show LEq    = "<="
  show GEq    = ">="


-- ---- BoolExpr ----------------------------------------------

instance Show BoolExpr where
  show BTrue          = "true"
  show BFalse         = "false"
  show (Not b)        = "not " ++ show b
  show (And b1 b2)    = "(" ++ show b1 ++ " and " ++ show b2 ++ ")"
  show (Or  b1 b2)    = "(" ++ show b1 ++ " or "  ++ show b2 ++ ")"
  show (Rel op e1 e2) = show e1 ++ " " ++ show op ++ " " ++ show e2


-- ---- Direction ---------------------------------------------

instance Show Direction where
  show TurnLeft  = "left"
  show TurnRight = "right"


-- ---- SensorType --------------------------------------------

instance Show SensorType where
  show DistanceSensor = "distance"
  show ColorSensor    = "color"
  show TouchSensor    = "touch"


-- ---- Stmt --------------------------------------------------

-- | Render a statement at a given indentation level.
showStmt :: Int -> Stmt -> String
showStmt i stmt = case stmt of
  Forward  e      -> pad i $ "forward "  ++ show e ++ " units"
  Backward e      -> pad i $ "backward " ++ show e ++ " units"
  Turn dir e      -> pad i $ "turn " ++ show dir ++ " " ++ show e ++ " degrees"
  Stop            -> pad i   "stop"

  SetSpeed e      -> pad i $ "set speed " ++ show e
  SetArm   e      -> pad i $ "set arm "   ++ show e
  OpenGripper     -> pad i   "open gripper"
  CloseGripper    -> pad i   "close gripper"

  ReadSensor v s  -> pad i $ v ++ " = read " ++ show s
  Assign     v e  -> pad i $ v ++ " = " ++ show e

  If cond th []   ->
      pad i ("if " ++ show cond ++ " then ") ++ showBlock i th

  If cond th el   ->
      pad i ("if " ++ show cond ++ " then ") ++ showBlock i th
      ++ " else " ++ showBlock i el

  While cond body ->
      pad i ("while " ++ show cond ++ " ") ++ showBlock i body

  Repeat n body   ->
      pad i ("repeat " ++ show n ++ " times ") ++ showBlock i body

  ProcDef name params body ->
      pad i ("procedure " ++ name
             ++ "(" ++ intercalate ", " params ++ ") ")
      ++ showBlock i body

  ProcCall name args ->
      pad i $ "call " ++ name
              ++ "(" ++ intercalate ", " (map show args) ++ ")"

-- | Render a block { stmts } with the body indented by 2 extra spaces.
showBlock :: Int -> [Stmt] -> String
showBlock i stmts =
  "{\n"
  ++ concatMap (\s -> showStmt (i + 2) s ++ "\n") stmts
  ++ replicate i ' ' ++ "}"

-- | Left-pad with spaces.
pad :: Int -> String -> String
pad i s = replicate i ' ' ++ s

instance Show Stmt where
  show s = showStmt 0 s


-- ============================================================
--  Example Programs
-- ============================================================

-- ------------------------------------------------------------
-- Example 1 — Square Path Navigation
--
-- The robot drives in a 1 m × 1 m square by repeating
-- "go forward 100 units, then turn right 90 degrees" four times.
--
-- Concrete syntax:
--
--   set speed 60
--   repeat 4 times {
--     forward 100 units
--     turn right 90 degrees
--   }
-- ------------------------------------------------------------

squarePath :: Program
squarePath =
  [ SetSpeed (Num 60)
  , Repeat (Num 4)
      [ Forward  (Num 100)
      , Turn TurnRight (Num 90)
      ]
  ]


-- ------------------------------------------------------------
-- Example 2 — Obstacle Avoidance (sensor-reactive)
--
-- The robot drives forward indefinitely.  On every iteration it
-- reads the front distance sensor; if an obstacle is closer than
-- 30 cm it stops, backs up slightly, and turns to find a clear
-- path before resuming.
--
-- Concrete syntax:
--
--   set speed 50
--   while true {
--     dist = read distance
--     if dist < 30 then {
--       stop
--       backward 20 units
--       turn right 45 degrees
--     } else {
--       forward 10 units
--     }
--   }
-- ------------------------------------------------------------

obstacleAvoidance :: Program
obstacleAvoidance =
  [ SetSpeed (Num 50)
  , While BTrue
      [ ReadSensor "dist" DistanceSensor
      , If (Rel Lt (Var "dist") (Num 30))
          [ Stop
          , Backward (Num 20)
          , Turn TurnRight (Num 45)
          ]
          [ Forward (Num 10)
          ]
      ]
  ]


-- ------------------------------------------------------------
-- Example 3 — Pick-and-Place Manipulation
--
-- A reusable procedure moves the robot to a pick location,
-- lowers the arm, grips an object, returns, then delivers it
-- to a drop location.  The main program calls it with specific
-- distances.
--
-- Concrete syntax:
--
--   procedure pickAndPlace(pickDist, dropDist) {
--     forward pickDist units
--     set arm 45
--     open gripper
--     set arm 90
--     close gripper
--     set arm 45
--     backward pickDist units
--     turn right 180 degrees
--     forward dropDist units
--     set arm 90
--     open gripper
--     set arm 45
--     close gripper
--     backward dropDist units
--     turn right 180 degrees
--   }
--   call pickAndPlace(50, 120)
-- ------------------------------------------------------------

pickAndPlace :: Program
pickAndPlace =
  [ ProcDef "pickAndPlace" ["pickDist", "dropDist"]
      [ Forward      (Var "pickDist")
      , SetArm       (Num 45)
      , OpenGripper
      , SetArm       (Num 90)
      , CloseGripper
      , SetArm       (Num 45)
      , Backward     (Var "pickDist")
      , Turn TurnRight (Num 180)
      , Forward      (Var "dropDist")
      , SetArm       (Num 90)
      , OpenGripper
      , SetArm       (Num 45)
      , CloseGripper
      , Backward     (Var "dropDist")
      , Turn TurnRight (Num 180)
      ]
  , ProcCall "pickAndPlace" [Num 50, Num 120]
  ]


-- ============================================================
--  Main — print all examples
-- ============================================================

main :: IO ()
main = do
  putStrLn "=== Example 1: Square Path Navigation ==="
  putStr (showProgram squarePath)

  putStrLn "\n=== Example 2: Obstacle Avoidance ==="
  putStr (showProgram obstacleAvoidance)

  putStrLn "\n=== Example 3: Pick-and-Place Manipulation ==="
  putStr (showProgram pickAndPlace)
