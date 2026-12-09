import Aoc26.Basic
import Std.Data.HashSet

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

def applyCom (x : Nat) (com : Com) : Nat :=
  match com with
  | Com.App y => (numToDigits x) ++ (numToDigits y) |> digitsToNum
  | Com.Mul y => x * y
  | Com.Div y =>  x / y
  | Com.Rep a b => (numToDigits x).map (fun d => if d == a then b else d) |> digitsToNum
  | Com.Oct => numToDigits x 8 |> digitsToNum
  | Com.Bksp => numToDigits x |>.pop |> digitsToNum

def parse (input : String) : Array Com :=
  input.split (·.isWhitespace) |>.filterMap parseCom |>.toArray

def tryAll (coms : Array Com) (disps : Std.HashSet Nat) : Std.HashSet Nat :=
  disps.iter.flatMap (fun d => coms.map (applyCom d) |>.iter) |>.fold (·.insert ·) ({})

def task01 (coms : Array Com) : Int :=
  let g0 : Std.HashSet Nat := {0}
  let g1 : Std.HashSet Nat := (tryAll coms g0) \ g0
  let g2 : Std.HashSet Nat := (tryAll coms g1) \ (g1 ∪ g0)
  let g3 : Std.HashSet Nat := tryAll coms g2   \ (g2 ∪ g1 ∪ g0)
  (g0 ∪ g1 ∪ g2 ∪ g3).iter.fold (· + ·) 0 |> Int.ofNat

def task02 (_ : Array Com) : Int := 0

def main := mainTemplate parse task01 task02
