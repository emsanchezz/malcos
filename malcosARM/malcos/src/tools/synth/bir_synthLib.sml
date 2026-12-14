structure bir_synthLib =
struct

datatype synth_excep = SynthUnsat | SynthTimeout | SynthError of string option

datatype 'a bir_synth =
         bir_synth of {
         expr : 'a,
         idx: Arbnum.num,
         addr: 'a,
         pos: int
         };

type instr_type = string;
datatype 'a SynthResult =
	 SynthBIR of 'a bir_synth | SynthException of synth_excep;

(* SynthOutput =
     - result (expr, idx, addr, pos) or exception
     - instruction type
     - (out-expr, output)
     - file
     - time
     - debug info
*)
datatype 'a SynthOutput =
	 SynthOutput of ('a SynthResult * instr_type option * (string option * string) * string * string * string option);

local

  open HolKernel Parse boolLib bossLib;

  (* error handling *)
  val libname = "bir_synthLib"
  val ERR = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

in

fun bir_synth_to_string (bir_synth {expr = e, idx = i, addr = a, pos = p}) =
    ("Expr:\n" ^ term_to_string e  ^ "\n" ^
     "Idx:\n"  ^ Arbnum.toString i ^ "\n" ^
     "Addr:\n" ^ term_to_string a  ^ "\n" ^
     "Pos:\n"  ^ Int.toString p    ^ "\n");

fun synth_except_to_string e =
    case e of
      SynthUnsat => "Unsat"
    | SynthTimeout => "Timeout"
    | SynthError NONE => "Error"
    | SynthError (SOME err) => "Error:\n" ^ err ^ "\n";

fun synth_result_to_string sr =
    case sr of
      SynthBIR bs => bir_synth_to_string bs
    | SynthException e => synth_except_to_string e;

fun is_synth_unsat_except bs =
    case bs of
	SynthException SynthUnsat => true
      | _ => false;

fun is_synth_except bs =
    case bs of
	SynthException _ => true
      | _ => false;

fun get_bir_synth sr =
    case sr of
      SynthBIR bs => bs
    | _ => raise ERR "get_bir_synth" "error: wrong type";

fun get_synth_result (SynthOutput (sr,_,_,_,_,_)) = sr;

fun bir_synth_compare
	(bir_synth {expr = e1, idx = i1, addr = a1, pos = p1})
	(bir_synth {expr = e2, idx = i2, addr = a2, pos = p2}) =
    (identical e1 e1) andalso
    i1 = i2 andalso
    (identical a1 a2) andalso
    p1 = p2;

fun synth_result_compare (sr1,sr2) =
    case (sr1,sr2) of
	(SynthException e1, SynthException e2) => e1 = e2
      | (SynthBIR bs1, SynthBIR bs2) => bir_synth_compare bs1 bs2
      | _ => false;

fun filter_bir_synth l =
    List.filter (not o is_synth_except) l;

fun rm_bir_synth_duplicates [] = []
  | rm_bir_synth_duplicates ((x as (bir_synth {expr = xexp, idx = xi, addr = xaddr, pos = xpos}))::xs) =
    x :: rm_bir_synth_duplicates (List.filter
      (fn (bir_synth {expr = yexp, idx = yi, addr = yaddr, pos = ypos}) =>
      not ((identical yexp xexp) andalso (identical yaddr xaddr) andalso (ypos = xpos))) xs);

fun print_synth_result sr =
    print ("Synthesis result: \n" ^ synth_result_to_string sr);


end (* local *)
end (* struct *)
