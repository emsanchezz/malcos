signature persistenceLib = sig

  val get_dotfree_time   : unit -> string;

  (* logging of holba run data and run context management *)
  (* ======================================== *)
  val run_log_prog       : string -> unit;
  val run_log_exp        : string -> unit;
  val run_log            : string -> unit;
  (* persistenceLib implicitly creates a run with first call, "finalize" completes the whole run and writes runtime *)
  val run_finalize       : unit   -> unit;
  (* manually start a new run with an optional description text *)
  val run_init           : string option -> unit;


  (* storing to logs *)
  (* ======================================== *)
  (* Inputs:
       - architecture
       - experiment program
       - run metadata (e.g. prog_gen_id)
     Returns id of program entry (prog_id)
   *)
  val run_create_prog :
    experimentsLib.experiment_arch ->
    experimentsLib.experiment_prog ->
    string ->
    (string * string) list ->
    embexp_logsLib.prog_handle;

  (* Inputs:
       - prog_id (see above)
       - type of experiment (e.g. exps2)
       - experiment run parameters (e.g. experiment_type_id/attacker_id)
       - states (e.g. state1, state2, train)
       - entry point
       - exit pints
       - run metadata (e.g. state_gen_id/obs_model_id)
     Returns experiment id (exp_id)
   *)
  val run_create_exp :
    embexp_logsLib.prog_handle ->
    experimentsLib.experiment_type ->
    string ->
    (string * experimentsLib.machineState) list ->
    Arbnum.num ->
    Arbnum.num list ->
    (string * string) list ->
    embexp_logsLib.exp_handle;


  (* holba run get and set functions *)
  (* ======================================== *)
  val get_holba_run_id_and_name    : unit   -> (embexp_logsLib.run_handle * string);
  val get_holba_run_prog_list_id   : unit   -> embexp_logsLib.prog_list_handle;
  val get_holba_run_exp_list_id    : unit   -> embexp_logsLib.exp_list_handle;

  val set_holba_run_id_by_name     : string -> string option -> unit;


  (* retrieving from logs *)
  (* ======================================== *)
  val runlogs_load_progs : string -> experimentsLib.experiment_prog list;

  val get_run_by_name             : string -> (embexp_logsLib.run_handle *
					       string *
					       embexp_logsLib.prog_list_handle *
					       embexp_logsLib.exp_list_handle);

  val get_prog_list_id_by_listname : string -> embexp_logsLib.prog_list_handle;
  val get_exp_list_id_by_listname  : string -> embexp_logsLib.exp_list_handle;
  val get_last_prog_list_id        : unit   -> embexp_logsLib.prog_list_handle;
  val get_last_exp_list_id         : unit   -> embexp_logsLib.exp_list_handle;
  val get_prog_listname            : embexp_logsLib.prog_list_handle -> string;
  val get_exp_listname             : embexp_logsLib.exp_list_handle -> string;


  val get_exp_metadata_value_by_kind : embexp_logsLib.exp_handle ->
				       string ->
				       string option ->
				       string option;
  val get_prog_metadata_value_by_kind_prefix : embexp_logsLib.prog_handle ->
					       string ->
					       string option ->
					       string option list;



  val check_exp_result : (int * embexp_logsLib.exp_handle) -> bool
  (* val filter_exp_list_executed : (int * embexp_logsLib.exp_handle) list -> (int * embexp_logsLib.exp_handle) list option *)
  val check_exp_list_is_running : (int * embexp_logsLib.exp_handle) list -> unit

  val run_exp_list : string -> string -> bool;

  val exps_group_by_prog_id :
    (int * (embexp_logsLib.prog_handle * (string * Json.json) list * Arbnum.num * Json.json)) list
      ->
      (embexp_logsLib.prog_handle *
        ((Arbnum.num * Json.json) *
          (int * (string * Json.json) list) list) list) list

end
