signature bir_st2ldLib =
sig
  include Abbrev;

  val st2ld_instrumentation : term -> Arbnum.num -> int -> bool -> term;
  val st2ld_shadow_instrumentation : (term list -> term list) -> term -> Arbnum.num -> int -> bool -> term;

end
