signature bir_branch_predictionLib =
sig
  include Abbrev;

  val branch_instrumentation : term -> Arbnum.num -> int -> bool -> term;
  val branch_shadow_instrumentation : (term list -> term list) -> term -> Arbnum.num -> int -> bool -> term;

end
