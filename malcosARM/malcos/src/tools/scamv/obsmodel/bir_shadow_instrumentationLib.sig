signature bir_shadow_instrumentationLib =
sig
  include Abbrev;

  val get_bir_successors : term -> term option list;
  val get_cjmp_predecessors : term -> term list -> term;
  val get_predecessors : term -> term list -> term list;

(* val traverse_graph : cfg_graph -> term -> term list -> term list -> term list -> term list * term list; *)
(* val traverse_graph_branch : cfg_graph -> int -> term -> term list -> term list -> term list * term list; *)
(* val update_node_guess_type_call : (term, term) Redblackmap.dict -> term list -> cfg_node -> cfg_node option; *)
(* val extract_branch_stmts : int -> term -> (term, term) Redblackmap.dict -> term list; *)

  val nub_with : ('a * 'a -> bool) -> 'a list -> 'a list;
  val bir_free_vars        : term -> term list;
  val bir_vars             : term -> term list;
  val bir_vars_no_mem      : term -> term list;

  val primed_term : term -> term;
  val mk_shadow_assignments : term list -> term list;

  val save_shadow_state : term list -> term list;

  val add_preamble_to_first_block  : term list -> term list -> term list;

  val extract_shadow_blocks : (term -> term) -> int -> term -> term -> (term, term) Redblackmap.dict -> term list;
  val mk_shadow_addr      : term -> term;
  val mk_shadow_label     : term -> term;
  val mk_shadow_blabelexp : term -> term;

  val add_obs_refined : (term list -> term list) -> term list -> term list;
  val obs_only_base_refined     : term list -> term list;
  val obs_all_refined           : term list -> term list;
  val obs_all_refined_but_first : term list -> term list;

end
