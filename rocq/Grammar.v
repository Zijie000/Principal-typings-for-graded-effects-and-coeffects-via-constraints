From Stdlib Require Import String List.
Import ListNotations.

Definition tvar := string.    (* type variables *)
Definition evar := string.    (* effect variables *)
Definition cvar := string.    (* coeffect variables *)
Definition eparam := string.  (* effect parameters *)
Definition cparam := string.  (* coeffect parameters *)
Definition base := string.    (* base types *)
Definition var := string.     (* term variables *)
Definition op := string.      (* operations *)


(* effect   e ::= 1 | p_E | e . f | epsilon *)
Inductive eff : Type :=
  | EOne
  | EParam (p : eparam)
  | EMul (e f : eff)
  | EVar (x : evar).

(* coeffect r ::= 0 | 1 | p_R | r + s | r . s | r *)
Inductive coeff : Type :=
  | CZero
  | COne
  | CParam (p : cparam)
  | CAdd (r s : coeff)
  | CMul (r s : coeff)
  | CVar (x : cvar).


(* A, B ::= o | a | A -> B | T_e A | D_r A *)
Inductive ty : Type :=
  | TBase (o : base)
  | TVar (a : tvar)
  | TArrow (A B : ty)
  | TMonad (e : eff) (A : ty)      (* T_e A *)
  | TComonad (r : coeff) (A : ty). (* D_r A *)



(* chi ::= A | G    G ::= [A]_r | G ∩ G *)
Definition discharged : Type := ty * coeff.  (* [A]_r *)
Definition discharged_intersection : Type :=
  discharged * list discharged.  (* [A_1]_{r_1} ∩ ... ∩ [A_n]_{r_n}, n >= 1 *)

Inductive assignment : Type :=
  | Linear (A : ty)                        (* A *)
  | Inter (G : discharged_intersection).   (* G *)

(* CONTEXT : Variable -> Assignment, a finite partial map *)
Definition context : Type := var -> option assignment.


(* t ::= x | \x. t | t t | op
       | <t> | let <x> = t in t
       | [t] | let [x] = t in t
   dist is not included. *)
Inductive term : Type :=
  | Var (x : var)
  | Lambda (x : var) (t : term)
  | App (t1 t2 : term)
  | Op (o : op)
  | Unit (t : term)                    (* <t>, the unit of the graded monad *)
  | LetT (x : var) (t1 t2 : term)      (* let <x> = t1 in t2 *)
  | Pr (t : term)                      (* [t], promotion *)
  | LetD (x : var) (t1 t2 : term).     (* let [x] = t1 in t2 *)


(* c ::= A = B | A <: B | e = f | r = s | e <= f | r <= s *)
Inductive constr : Type :=
  | TyEq (A B : ty)
  | TySub (A B : ty)
  | EffEq (e f : eff)
  | CoeffEq (r s : coeff)
  | EffLe (e f : eff)
  | CoeffLe (r s : coeff).

Definition constraints : Type := list constr.

(* residue constraints  rho ::= a <: b | e <= f | r <= s *)
Inductive residue : Type :=
  | RSub (a b : tvar)
  | REffLe (e f : eff)
  | RCoeffLe (r s : coeff).

(* pi ::= o | a | pi -> pi | T pi | D pi *)
Inductive shape : Type :=
  | SBase (o : base)
  | SVar (a : tvar)
  | SArrow (p1 p2 : shape)
  | SMonad (p : shape)
  | SComonad (p : shape).
