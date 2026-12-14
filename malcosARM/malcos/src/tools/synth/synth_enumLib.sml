structure synth_enumLib =
struct
local

    open HolKernel Parse boolLib bossLib;
    open bslSyntax;
    open listSyntax;
    open bir_programSyntax;

    open bir_exp_memTheory bir_exp_memSyntax;
    open bir_valuesTheory bir_valuesSyntax;
    open bir_expTheory bir_envSyntax bir_expSyntax;
    open bir_immTheory bir_immSyntax;
    open bir_interval_expTheory;
    open bir_typing_expTheory;
    open bir_bool_expSyntax;
    open numSyntax;

  (* error handling *)
  val libname = "synth_enumLib"
  val ERR = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

in


type non_terminal = string;
type terminal = string;
datatype symbol = Terminal of terminal | NonTerminal of non_terminal;
type rule = symbol list;
type grammar = (non_terminal * rule list) list;


val grammar = [
    ("exp", [
     [Terminal "1"],
     [Terminal "var X"],
     [Terminal "var Y"],
     (* [Terminal "not",   NonTerminal "exp"], *)
     [Terminal "and",   NonTerminal "exp",  NonTerminal "exp"],
     (* [Terminal "or",   NonTerminal "exp",  NonTerminal "exp"], *)
     [Terminal "xor",   NonTerminal "exp",  NonTerminal "exp"],
     [Terminal "lt",  NonTerminal "exp",  NonTerminal "exp"],
     [Terminal "ite",  NonTerminal "exp",  NonTerminal "exp", NonTerminal "exp"]
    ])
]: grammar;



fun expand_rule grammar depth rule =
    let
      fun expand_symbol grammar symbol depth =
	case symbol of
	    Terminal t => [[t]]
	  | NonTerminal nt =>
	    if depth <= 0 then [[]]
	    else
	      (case List.find (fn (lhs, _) => lhs = nt) grammar of
		   NONE => [[]]
		 | SOME (_, rules) =>
		   List.concat (map (expand_rule grammar (depth - 1)) rules));
    in
      case rule of
          [] => [[]]
	| sym::syms =>
          let
	    val expansions = expand_symbol grammar sym depth;
	    val rest = expand_rule grammar (depth - 1) syms;
          in
	    List.concat (map (fn e => map (fn r => e @ r) rest) expansions)
          end
    end;

(*

(* val _ = PolyML.print_depth 1000; *)

expand_rule grammar 3 [(NonTerminal "exp")];

*)






exception ParseError;
fun parse_bir_exp tokens =
    let
      fun bbinop mkf p xs =
	(fn (y,ys) => (fn (z,zs) => (mkf (y,z), zs)) (p ys)) (p xs);

      fun parse [] = raise ParseError
	| parse (t::ts) =
	  if String.isPrefix "var" t then
	    (bden (bvar (String.extract (t, 4, NONE)) (gen_mk_BType_Imm 64)), ts)
	  else if List.all Char.isDigit (String.explode t) then
	    (bconstimm (mk_Imm_of_num 64 (Arbnum.fromString t)), ts)
	  else if t = "and" then
	    bbinop band parse ts
	  else if t = "or" then
	    bbinop bor parse ts
	  else if t = "xor" then
	    bbinop bxor parse ts
	  else if t = "add" then
	    bbinop bplus parse ts
	  else if t = "sub" then
	    bbinop bminus parse ts
	  else if t = "mul" then
	    bbinop bmult parse ts
	  else if t = "div" then
	    bbinop bdiv parse ts
	  else if t = "sdiv" then
	    bbinop bsdiv parse ts
	  else if t = "mod" then
	    bbinop bmod parse ts
	  else if t = "smod" then
	    bbinop bsmod parse ts
	  else if t = "lshl" then
	    bbinop blshift parse ts
	  else if t = "rshr" then
	    bbinop brshift parse ts
	  else if t = "srshr" then
	    bbinop bsrshift parse ts
	  else if t = "eq" then
	    bbinop beq parse ts
          else if t = "lt" then
	    bbinop blt parse ts
	  else if t = "slt" then
	    bbinop bslt parse ts
	  else if t = "le" then
	    bbinop ble parse ts
          else if t = "sle" then
	    bbinop bsle parse ts
	  else if t = "neg" then
	    (fn (x,xs) => (bchsign x, xs)) (parse ts)
	  else if t = "not" then
	    (fn (x,xs) => (bnot x, xs)) (parse ts)
	  else if t = "ite" then
	    (fn (x,xs) => (fn (y,ys) => (fn (z,zs) =>
	      (bite (x,y,z), zs)) (parse ys)) (parse xs)) (parse ts)
	  else
	    raise ERR "parse_bir_exp" ("unknown token: " ^ t);
    in
      case parse tokens of
	(bexp, []) => bexp
      | _ => raise ERR "parse_bir_exp" "unconsumed tokens after parsing"
    end;

(*

parse_bir_exp ["xor", "and", "xor", "var X", "and", "var Y", "1", "0", "not", "var Z"];
parse_bir_exp ["mod", "add", "34", "ite", "lt", "var R30", "12", "0", "var ProcState_N", "1"];

*)


local
open bir_exec_expLib;

(*
 val exp = “(BExp_BinExp BIExp_Plus
			 (BExp_Den (BVar "R2" (BType_Imm Bit64)))
			 (BExp_Den (BVar "R3" (BType_Imm Bit64))))”;

 val vars = [“BVar "R2" (BType_Imm Bit64)”, “BVar "R3" (BType_Imm Bit64)”];
 (* val env = bir_exec_env_initd_env vars; *)

 val env = “BEnv
	    (K NONE)⦇
           "R2" ↦ SOME (BVal_Imm (Imm64 1w));
	   "R3" ↦ SOME (BVal_Imm (Imm64 2w))
	   ⦈”;

 val t = ``bir_eval_exp ^exp ^env``;

 val var_eq_thms = gen_var_eq_thms vars;
 val _ = bir_exec_exp_conv var_eq_thms t;

 *)

fun bir_exec_env_set_env vars vals =
    let
	val var_pairs = zip (List.map dest_BVar vars) vals;
	val var_assigns = List.map (fn ((n,t),v) =>
				       (n, ((snd o dest_eq o concl o EVAL) “SOME ^(mk_BVal_Imm v)”))) var_pairs;

	val env_empty = ``(K NONE) : string -> bir_val_t option``;

	fun list_mk_update ([], env) = env
	  | list_mk_update (h::l, env) = list_mk_update (l, mk_comb (mk_update h, env));

	val env = mk_BEnv (list_mk_update (List.rev var_assigns, env_empty));
    in
	env
    end;

in
fun eval_candidate cand vars (inputs,output) =
    let
      val env = bir_exec_env_set_env vars inputs;
      val t = “bir_eval_exp ^cand ^env”;

      val var_eq_thms = gen_var_eq_thms vars;
      val thm = bir_exec_exp_conv var_eq_thms t;
      val res = (snd o dest_eq o concl) thm;
    in
      if is_some res then
	let
	  val out = dest_BVal_Imm (dest_some res);
	in
	  identical out output
	end
      else
	false
    end

end;

fun find_solution candidates vars examples =
    case List.find (fn cand => List.all (fn e => eval_candidate cand vars e) examples) candidates of
	SOME bexp => bexp
      | NONE => raise ERR "find_solution" "solution not found";

fun measure_time s f =
  let
    val timer = bir_miscLib.timer_start 0;
    val y = f;
    val _ = bir_miscLib.timer_stop (fn time_s => print (s ^ " took " ^ time_s ^ "\n")) timer;
  in
    y
  end;

fun enum_synth bvars birexamples max_depth =
    let
      val candidates = measure_time "expand_rule" (expand_rule grammar max_depth [(NonTerminal "exp")]);
      val bir_candidates = List.foldl (fn (c,l) => ((parse_bir_exp c)::l)
			    handle ParseError => l) [] candidates;

      val sol = measure_time "find_solution" (find_solution bir_candidates bvars birexamples);
      val _ = print ("Solution:\n" ^ (term_to_string sol) ^ "\n");
    in
      sol
    end;






(*
val spec =
   “BExp_IfThenElse
      (BExp_BinPred BIExp_LessThan (BExp_Den (BVar "X" (BType_Imm Bit64)))
         (BExp_Den (BVar "Y" (BType_Imm Bit64))))
      (BExp_Den (BVar "Y" (BType_Imm Bit64)))
      (BExp_Den (BVar "X" (BType_Imm Bit64)))”;
*)

val examples = [
    ([1, 2], 2),
    ([23, 8], 23),
    ([4, 97], 97),
    ([6, 5], 6),
    ([10, 0], 10)
];
fun mk_bir_imm_t x = mk_Imm_of_num 64 (Arbnum.fromInt x);
val bir_examples = map (fn (ins,out) => (map mk_bir_imm_t ins, mk_bir_imm_t out)) examples;
val bvars = [``(BVar "X" (BType_Imm Bit64))``, ``(BVar "Y" (BType_Imm Bit64))``];

(* val _ = enum_synth bvars bir_examples 6; *)

end (* local *)
end (* struct *)
