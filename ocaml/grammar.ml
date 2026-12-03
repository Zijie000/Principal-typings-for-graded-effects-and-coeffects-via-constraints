type tvar = string     (* type variables *)
type evar = string     (* effect variables *)
type cvar = string     (* coeffect variables *)
type eparam = string   (* effect parameters *)
type cparam = string   (* coeffect parameters *)
type base = string     (* base types *)
type var = string      (* term variables *)
type op = string       (* operations *)


(* effect   e ::= 1 | p_E | e . f | epsilon *)
type eff =
  | EOne
  | EParam of eparam
  | EMul of eff * eff
  | EVar of evar

(* coeffect r ::= 0 | 1 | p_R | r + s | r . s | r *)
type coeff =
  | CZero
  | COne
  | CParam of cparam
  | CAdd of coeff * coeff
  | CMul of coeff * coeff
  | CVar of cvar


(* A, B ::= o | a | A -> B | T_e A | D_r A *)
type ty =
  | TBase of base
  | TVar of tvar
  | TArrow of ty * ty
  | TMonad of eff * ty      (* T_e A *)
  | TComonad of coeff * ty  (* D_r A *)



(* chi ::= A | G    G ::= [A]_r | G ∩ G *)
type discharged = ty * coeff                       (* [A]_r *)
type discharged_intersection = discharged * discharged list   (* [A_1]_{r_1} ∩ ... ∩ [A_n]_{r_n}, n >= 1 *)

type assignment =
  | Linear of ty            (* A *)
  | Inter of discharged_intersection   (* G *)

(* CONTEXT : Variable -> Assignment, a finite partial map *)
module VarMap = Map.Make (String)
type context = assignment VarMap.t


(* t ::= x | \x. t | t t | op
       | <t> | let <x> = t in t
       | [t] | let [x] = t in t
   dist is not included. *)
type term =
  | Var of var
  | Lambda of var * term
  | App of term * term
  | Op of op
  | Unit of term               (* <t>, the unit of the graded monad *)
  | LetT of var * term * term    (* let <x> = t1 in t2 *)
  | Pr of term                   (* [t], promotion *)
  | LetD of var * term * term    (* let [x] = t1 in t2 *)


(* c ::= A = B | A <: B | e = f | r = s | e <= f | r <= s *)
type constr =
  | TyEq of ty * ty
  | TySub of ty * ty
  | EffEq of eff * eff
  | CoeffEq of coeff * coeff
  | EffLe of eff * eff
  | CoeffLe of coeff * coeff

type constraints = constr list

(* residue constraints  rho ::= a <: b | e <= f | r <= s *)
type residue =
  | RSub of tvar * tvar
  | REffLe of eff * eff
  | RCoeffLe of coeff * coeff

(* pi ::= o | a | pi -> pi | T pi | D pi *)
type shape =
  | SBase of base
  | SVar of tvar
  | SArrow of shape * shape
  | SMonad of shape
  | SComonad of shape