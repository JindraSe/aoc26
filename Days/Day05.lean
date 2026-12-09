import Aoc26.Basic
import Std.Data.HashSet

abbrev Gen := Std.HashSet Nat

inductive Com where
  | App (x : Nat)
  | Mul (x : Nat)
  | Div (x : Nat)
  | Rep (a b : Nat)
  | Oct
  | Bksp

def digitsToNum (x : Array Nat) : Nat := x.foldl (init := 0) (· * 10 + ·)
partial def numToDigits (x : Nat) (base : Nat := 10) : Array Nat := 
  if x < base then #[x] else (numToDigits (x / base) base).push (x % base)

def parseCom (comS : String.Slice) : Option Com := do
  let unleftbracketed ← comS.dropPrefix? "["
  let unbracketed ← unleftbracketed.dropSuffix? "]"
  if let some digits := unbracketed.dropPrefix? "*" then
    return Com.Mul ((← digits.toNat?))
  if let some digits := unbracketed.dropPrefix? "/" then
    return Com.Div ((← digits.toNat?))
  if unbracketed == "oct" then
    return Com.Oct
  if unbracketed == "bksp" then
    return Com.Bksp
  match unbracketed.toString.splitOn "->" with
  | [ad, bd] => return Com.Rep (← ad.toNat?) (← bd.toNat?)
  | _ => return Com.App ((← unbracketed.toNat?))

def applyCom (x : Nat) (com : Com) (safe : Bool := False) : Nat :=
  let res := match com with
  | Com.App y => (numToDigits x) ++ (numToDigits y) |> digitsToNum
  | Com.Mul y => x * y
  | Com.Div y =>  x / y
  | Com.Rep a b => (numToDigits x).map (fun d => if d == a then b else d) |> digitsToNum
  | Com.Oct => numToDigits x 8 |> digitsToNum
  | Com.Bksp => numToDigits x |>.pop |> digitsToNum
  if safe && res > 9999 then x else res

def parse (input : String) : Array Com :=
  input.split (·.isWhitespace) |>.filterMap parseCom |>.toArray

def nextGen (coms : Array Com) (gen : Gen) (safe : Bool := False) : Gen :=
  gen.iter.flatMap (fun d => coms.map (applyCom (safe := safe) d) |>.iter)
    |>.fold (·.insert ·) ({})

def task01 (coms : Array Com) : Int :=
  let g0 : Gen := {0}
  let g1 : Gen := (nextGen coms g0) \ g0
  let g2 : Gen := (nextGen coms g1) \ (g1 ∪ g0)
  let g3 : Gen := nextGen coms g2   \ (g2 ∪ g1 ∪ g0)
  (g0 ∪ g1 ∪ g2 ∪ g3).iter.fold (· + ·) 0 |> Int.ofNat

partial def task02 (coms : Array Com) : Int :=
  let rec ffp (reachable cgen : Gen) : Gen :=
    let ngen := (nextGen coms cgen True) \ reachable 
    if ngen.size == 0 then
      reachable
    else
      ffp (reachable ∪ ngen) ngen
  ffp {0} {0} |>.iter.fold (· + ·) 0 |> Int.ofNat

def main := mainTemplate parse task01 task02
