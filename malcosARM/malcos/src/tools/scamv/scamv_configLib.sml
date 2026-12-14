structure scamv_configLib : scamv_configLib =
struct

open holba_entryLib;

  (* error handling *)
  val libname  = "scamv_configLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

datatype 'cfg opt_entry =
         Arity0 of string * string * string * ('cfg -> bool -> 'cfg)
         | Arity1 of string * string * string * ('cfg -> string -> 'cfg)

datatype gen_type = gen_rand
                  | prefetch_strides
                  | qc
                  | slice
                  | from_file
                  | from_list
                  | from_binary
                  | from_llvm

datatype obs_model = mem_address_pc
                   | mem_address_pc_lspc
                   | cache_tag_index
                   | cache_tag_only
                   | cache_index_only
                   | cache_tag_index_pc
                   | cache_tag_index_part
                   | cache_tag_index_part_page
                   | cache_speculation
                   | cache_speculation_idx
                   | cache_speculation_first
                   | cache_straightline
                   | cache_st2ld_bypass
                   | pc_only
                   | empty
                   | rfc
                   | silent_store
                   | mul
                   | ibex_small
                   | ibex_mult_div
                   | ibex_slice
                   | ibex_opt
                   | synth

datatype hw_obs_model = hw_cache_tag_index
                      | hw_cache_index_numvalid
                      | hw_cache_tag_index_part
                      | hw_cache_tag_index_part_page
                      | hw_cycles

type scamv_config = { max_iter  : int,
                      prog_size : int,
                      max_tests : int,
                      enumerate : bool,
                      generator : gen_type,
                      generator_param : string option,
                      obs_model : obs_model,
                      refined_obs_model : obs_model option,
                      obs_projection : int,
                      hw_obs_model : hw_obs_model,
                      verbosity : int,
                      seed_rand : bool,
                      seed_manual : real option,
                      do_training : bool,
                      run_description : string option,
                      run_name : string option,
                      exec_conc : bool,
                      angr_symbexec : bool,
                      do_patching : bool,
                      do_obs_synthesis : bool,
                      synth_depth : string option,
                      synth_counterexamples : int option,
                      do_synth_w_pos_examples : int option,
                      do_synth_ground_truth_eval : obs_model option,
                      do_synth_eval : int option,
                      do_contract_obs_model_synth : bool,
                      do_com_synth_eval : int option,
                      use_contract_obs_model : bool
                    }

val default_cfg = { max_iter  = 10
                  , prog_size = 5
                  , max_tests = 4
                  , enumerate = false
                  , generator = gen_rand
                  , generator_param = NONE
                  , obs_model = cache_tag_index
                  , refined_obs_model = NONE
                  , obs_projection = 1
                  , hw_obs_model = hw_cache_tag_index
                  , verbosity = 1
                  , seed_rand = true
                  , seed_manual = NONE
                  , do_training = false
                  , run_description = NONE
                  , run_name = NONE
                  , exec_conc = false
                  , angr_symbexec = false
                  , do_patching = false
                  , do_obs_synthesis = false
                  , synth_depth = NONE
                  , synth_counterexamples = NONE
                  , do_synth_w_pos_examples = NONE
                  , do_synth_ground_truth_eval = NONE
                  , do_synth_eval = NONE
                  , do_contract_obs_model_synth = false
                  , do_com_synth_eval = NONE
                  , use_contract_obs_model = false
                  }

fun gen_type_fromString gt =
    case gt of
        "rand"             => SOME gen_rand
      | "prefetch_strides" => SOME prefetch_strides
      | "qc"               => SOME qc
      | "slice"            => SOME slice
      | "file"             => SOME from_file
      | "list"             => SOME from_list
      | "binary"           => SOME from_binary
      | "llvm"             => SOME from_llvm
      | _                  => NONE

fun obs_model_fromString om =
    case om of
        "mem_address_pc"            => SOME mem_address_pc
      | "mem_address_pc_lspc"       => SOME mem_address_pc_lspc
      | "cache_tag_index"           => SOME cache_tag_index
      | "cache_tag_only"            => SOME cache_tag_only
      | "cache_index_only"          => SOME cache_index_only
      | "cache_tag_index_pc"        => SOME cache_tag_index_pc
      | "cache_tag_index_part"      => SOME cache_tag_index_part
      | "cache_tag_index_part_page" => SOME cache_tag_index_part_page
      | "cache_speculation"         => SOME cache_speculation
      | "cache_speculation_idx"     => SOME cache_speculation_idx
      | "cache_speculation_first"   => SOME cache_speculation_first
      | "cache_straightline"        => SOME cache_straightline
      | "cache_st2ld_bypass"        => SOME cache_st2ld_bypass
      | "pc_only"                   => SOME pc_only
      | "empty"                     => SOME empty
      | "rfc"                       => SOME rfc
      | "silent_store"              => SOME silent_store
      | "mul"                       => SOME mul
      | "ibex_small"                => SOME ibex_small
      | "ibex_mult_div"             => SOME ibex_mult_div
      | "ibex_slice"                => SOME ibex_slice
      | "ibex_opt"                  => SOME ibex_opt
      | "synth"                     => SOME synth
      | _                           => NONE

fun hw_obs_model_fromString hwom =
    case hwom of
        "hw_cache_tag_index"           => SOME hw_cache_tag_index
      | "hw_cache_index_numvalid"      => SOME hw_cache_index_numvalid
      | "hw_cache_tag_index_part"      => SOME hw_cache_tag_index_part
      | "hw_cache_tag_index_part_page" => SOME hw_cache_tag_index_part_page
      | "hw_cycles"                    => SOME hw_cycles
      | _                              => NONE

(* setter boilerplate because SML doesn't have lenses *)

fun set_max_iter (cfg : scamv_config) n =
    { max_iter = n,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg,
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_prog_size (cfg : scamv_config) n =
    { max_iter = # max_iter cfg,
      prog_size = n,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_max_tests (cfg : scamv_config) n =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = n,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_enumerate (cfg : scamv_config) enum =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = enum,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg,
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_generator (cfg : scamv_config) gen =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = gen,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_generator_param (cfg : scamv_config) gen_param =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = gen_param,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_obs_model (cfg : scamv_config) om =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = om,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_refined_obs_model (cfg : scamv_config) om =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = om,
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_obs_projection (cfg : scamv_config) obs_number =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg,
      obs_projection = obs_number,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_hw_obs_model (cfg : scamv_config) hwom =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = hwom,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_verbosity (cfg : scamv_config) v =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = v,
      seed_rand = # seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_seed_rand (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = s,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_seed_manual (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = # seed_rand cfg,
      seed_manual = s,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_training (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = s,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_run_description (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = s,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_run_name (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = s,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_exec_conc (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = s,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_angr_symb_exec (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = s,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_patching (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = s,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_obs_synthesis (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = s,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_synth_depth (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = s,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_synth_counterexamples (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = s,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_synth_w_pos_examples (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = s,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_synth_ground_truth_eval (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = s,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_synth_eval (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = s,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_contract_obs_model_synth (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = s,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_do_com_synth_eval (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = s,
      use_contract_obs_model = # use_contract_obs_model cfg };

fun set_use_contract_obs_model (cfg : scamv_config) s =
    { max_iter = # max_iter cfg,
      prog_size = # prog_size cfg,
      max_tests = # max_tests cfg,
      enumerate = # enumerate cfg,
      generator = # generator cfg,
      generator_param = # generator_param cfg,
      obs_model = # obs_model cfg,
      refined_obs_model = # refined_obs_model cfg, 
      obs_projection = # obs_projection cfg,
      hw_obs_model = # hw_obs_model cfg,
      verbosity = # verbosity cfg,
      seed_rand = #seed_rand cfg,
      seed_manual = # seed_manual cfg,
      do_training = # do_training cfg,
      run_description = # run_description cfg,
      run_name = # run_name cfg,
      exec_conc = # exec_conc cfg,
      angr_symbexec = # angr_symbexec cfg,
      do_patching = # do_patching cfg,
      do_obs_synthesis = # do_obs_synthesis cfg,
      synth_depth = # synth_depth cfg,
      synth_counterexamples = # synth_counterexamples cfg,
      do_synth_w_pos_examples = # do_synth_w_pos_examples cfg,
      do_synth_ground_truth_eval = # do_synth_ground_truth_eval cfg,
      do_synth_eval = # do_synth_eval cfg,
      do_contract_obs_model_synth = # do_contract_obs_model_synth cfg,
      do_com_synth_eval = # do_com_synth_eval cfg,
      use_contract_obs_model = s };

fun set_hsmtltl (cfg : scamv_config) s =
    (Library.trace := s; cfg);

(* end boilerplate *)


local
fun yaml_to_json_str file =
  let
    val script =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("HOLBA_DIR")) of
          NONE => raise ERR "yaml_to_json_str" "the environment variable HOLBA_DIR is not set"
        | SOME p => (p ^ "/src/shared/yaml_to_json.py");

    val cmd = "python3 " ^ script ^ " " ^ file;
    val json_str = bir_exec_wrapLib.get_exec_output cmd;
  in
    json_str
  end;

val as_bool     = fn (Json.BOOL b)   => SOME b                   | _ => NONE;
val as_str      = fn (Json.STRING s) => SOME s                   | _ => NONE;
val as_int      = fn (Json.NUMBER n) => SOME (Arbnum.toInt n)    | _ => NONE;
val as_real     = fn (Json.STRING s) => SOME (Real.fromString s) | _ => NONE;
val as_bool_neg = fn (Json.BOOL b)   => SOME (not b)             | _ => NONE;

fun as_str_parsed f =
  fn Json.STRING s =>
    (case f s of
      SOME v => SOME v
    | NONE   => raise ERR "as_str_parsed" ("invalid value: " ^ s))
  | _ => NONE;

in

fun parse_json_config (cfg : scamv_config) json_str =
  let
    val json_pairs =
      case Json.parse json_str of
        Json.OK json_obj =>
          (case json_obj of
            Json.OBJECT pairs => pairs
          | _                 => raise ERR "parse_json_config" "expected a JSON object")
      | Json.ERROR e     => raise ERR "parse_json_config" ("error parsing JSON: " ^ e);

    fun lookup_json k =
      case List.find (fn (key, _) => key = k) json_pairs of
        SOME (_, v) => SOME v
      | NONE        => NONE;

    fun get f k default =
      case lookup_json k of
        SOME json_val =>
          (case f json_val of
            SOME v => v
          | NONE   => raise ERR "parse_json_config::get" ("wrong type for key: " ^ k))
      | NONE          => default;

    fun get_opt f k default =
      case lookup_json k of
        SOME json_val =>
          (case f json_val of
            SOME v => SOME v
          | NONE   => raise ERR "parse_json_config::get_opt" ("wrong type for key: " ^ k))
      | NONE          => default;

  in
    { max_iter          = get as_int      "max_iter" (# max_iter cfg),
      prog_size         = get as_int      "prog_size" (# prog_size cfg),
      max_tests         = get as_int      "max_tests" (# max_tests cfg),
      enumerate         = get as_bool     "enumerate" (# enumerate cfg),
      generator         = get (as_str_parsed gen_type_fromString) "generator" (# generator cfg),
      generator_param   = get_opt as_str  "generator_param" (# generator_param cfg),
      obs_model         = get (as_str_parsed obs_model_fromString) "obs_model" (# obs_model cfg),
      refined_obs_model = get_opt (as_str_parsed obs_model_fromString) "refined_obs_model" (# refined_obs_model cfg),
      obs_projection    = get as_int      "obs_projection" (# obs_projection cfg),
      hw_obs_model      = get (as_str_parsed hw_obs_model_fromString) "hw_obs_model" (# hw_obs_model cfg),
      verbosity         = get as_int      "verbosity" (# verbosity cfg),
      seed_rand         = get as_bool_neg "fix_rand_seed" (#seed_rand cfg),
      seed_manual       = get as_real     "choose_rand_seed" (# seed_manual cfg),
      do_training       = get as_bool     "training" (# do_training cfg),
      run_description   = get_opt as_str  "run_description" (# run_description cfg),
      run_name          = get_opt as_str  "run_name" (# run_name cfg),
      exec_conc         = get as_bool     "exec_conc" (# exec_conc cfg),
      angr_symbexec     = get as_bool     "angr_symbexec_on" (# angr_symbexec cfg),
      do_patching       = get as_bool     "patching" (# do_patching cfg),
      do_obs_synthesis  = get as_bool     "obs_synthesis" (# do_obs_synthesis cfg),
      synth_depth       = get_opt as_str  "synth_depth" (# synth_depth cfg),
      synth_counterexamples       = get_opt as_int "synth_counterexamples" (# synth_counterexamples cfg),
      do_synth_w_pos_examples     = get_opt as_int "synth_w_pos_examples" (# do_synth_w_pos_examples cfg),
      do_synth_ground_truth_eval  = get_opt (as_str_parsed obs_model_fromString) "synth_ground_truth_eval" (# do_synth_ground_truth_eval cfg),
      do_synth_eval               = get_opt as_int "synth_evaluation" (# do_synth_eval cfg),
      do_contract_obs_model_synth = get as_bool    "contract_obs_model_synth" (# do_contract_obs_model_synth cfg),
      do_com_synth_eval           = get_opt as_int "com_synth_evaluation" (# do_com_synth_eval cfg),
      use_contract_obs_model      = get as_bool    "use_contract_obs_model" (# use_contract_obs_model cfg) }
  end;

fun load_config_file (cfg : scamv_config) file =
  parse_json_config cfg (yaml_to_json_str file);

end


local
    fun handle_conv_arg_with str_conv f cfg str =
        let val SOME n = str_conv str
        in
            f cfg n
        end;
in
val opt_table =
    [ Arity1 ("i", "max_iter", "Number of pipeline iterations",
              handle_conv_arg_with Int.fromString set_max_iter)
    , Arity1 ("v", "verbosity", "Verbosity level (0 = quiet, 10 = show me everything)",
              handle_conv_arg_with Int.fromString set_verbosity)
    , Arity1 ("sz", "prog_size", "Size hint for program generator",
              handle_conv_arg_with Int.fromString set_prog_size)
    , Arity1 ("t", "max_tests", "Number of state pairs to generate per iteration",
              handle_conv_arg_with Int.fromString set_max_tests)
    , Arity0 ("enum", "enumerate", "enable enumeration for test case generation",
              fn cfg => fn b => set_enumerate cfg b)
    , Arity1 ("gen", "generator", "Program generator",
              handle_conv_arg_with gen_type_fromString set_generator)
    , Arity1 ("genpar", "generator_param", "Program generator parameter",
              handle_conv_arg_with (fn x => SOME (SOME x)) set_generator_param)
    , Arity1 ("om", "obs_model", "Observation model",
              handle_conv_arg_with obs_model_fromString set_obs_model)
    , Arity1 ("rom", "refined_obs_model", "Refined observation model",
              handle_conv_arg_with (SOME o obs_model_fromString) set_refined_obs_model)
    , Arity1 ("proj", "obs_projection", "Observation projection",
              handle_conv_arg_with Int.fromString set_obs_projection)
    , Arity1 ("hwom", "hw_obs_model", "HW observation model",
              handle_conv_arg_with hw_obs_model_fromString set_hw_obs_model)
    , Arity0 ("frs", "fix_rand_seed", "Fix the seed for the random number generators (for debugging and testing).",
              fn cfg => fn b => set_seed_rand cfg (not b))
    , Arity1 ("crs", "choose_rand_seed", "Choose the seed for the random number generators (for debugging and testing).",
              handle_conv_arg_with (SOME o Real.fromString) set_seed_manual)
    , Arity0 ("T", "training", "Train branch predictor (only works if observing PC)",
              fn cfg => fn b => set_do_training cfg b)
    , Arity1 ("rundes", "run_description", "Run description text",
              handle_conv_arg_with (fn x => SOME (SOME x)) set_run_description)
    , Arity1 ("run", "run_name", "Run name to continue",
              handle_conv_arg_with (fn x => SOME (SOME x)) set_run_name)
    , Arity0 ("ec", "exec_conc", "Execute generated states to validate obs eq",
              fn cfg => fn b => set_exec_conc cfg b)
    , Arity0 ("angr_on", "angr_symbexec_on", "Use angr symbolic execution",
              fn cfg => fn b => set_angr_symb_exec cfg  b)
    , Arity0 ("patch", "patching", "Program patching (only fence insertion in LLVM programs)",
              fn cfg => fn b => set_do_patching cfg b)
    , Arity0 ("obs_synth", "obs_synthesis", "Obs model synthesis",
              fn cfg => fn b => set_do_obs_synthesis cfg b)
    , Arity1 ("synth_d", "synth_depth", "Synthesis depth",
              handle_conv_arg_with (fn x => SOME (SOME x)) set_synth_depth)
    , Arity1 ("synth_cex", "synth_counterexamples", "Number of counterexamples for the synthesis",
              handle_conv_arg_with (SOME o Int.fromString) set_synth_counterexamples)
    , Arity1 ("synth_w_pex", "synth_w_pos_examples", "Number of positive examples for the synthesis",
              handle_conv_arg_with (SOME o Int.fromString) set_do_synth_w_pos_examples)
    , Arity1 ("synth_gt", "synth_ground_truth_eval", "Ground truth observation model for the synthesis",
              handle_conv_arg_with (SOME o obs_model_fromString) set_do_synth_ground_truth_eval)
    , Arity1 ("synth_eval", "synth_evaluation", "Number of experiments to evaluate the synthesis",
              handle_conv_arg_with (SOME o Int.fromString) set_do_synth_eval)
    , Arity0 ("com_synth", "contract_obs_model_synth", "Contract Obs Model synthesis",
	      fn cfg => fn b => set_do_contract_obs_model_synth cfg b)
    , Arity1 ("com_synth_eval", "com_synth_evaluation", "Number of experiments to evaluate the Contract synthesis",
              handle_conv_arg_with (SOME o Int.fromString) set_do_com_synth_eval)
    , Arity0 ("use_com", "use_contract_obs_model", "Use Contract Obs Model",
	      fn cfg => fn b => set_use_contract_obs_model cfg b)
    , Arity1 ("hsmtltl", "holsmt_library_trace_level", "Set HolSmt library trace level (e.g., 4 to keep z3 temporary exchange files)",
              handle_conv_arg_with Int.fromString set_hsmtltl)
    ];
end

fun opt_strings (Arity1 (s, l, _, _)) = (s,l)
  | opt_strings (Arity0 (s, l, _, _)) = (s,l)

fun match_opt str (short_name, long_name) =
    str = ("-" ^ short_name) orelse str = ("--" ^ long_name)

exception OptNotFound of string;
fun opt_lookup tok [] = raise (OptNotFound tok)
  | opt_lookup tok (entry :: es) =
    if match_opt tok (opt_strings entry)
    then entry
    else opt_lookup tok es

fun print_scamv_opt_usage () =
    let fun separation x = if x >= 32
                           then "\t"
                           else implode (List.tabulate (32 - x, fn _ => #" "));
        fun print_entry entry =
            case entry of
                Arity1 (s, l, desc, _) =>
                let val first_part = "-" ^ s ^ " <arg>, --" ^ l ^ " <arg>"
                in
                    print (first_part ^ separation (size first_part) ^ desc ^ "\n")
                end
              | Arity0 (s, l, desc, _) =>
                let val first_part = "-" ^ s ^ ", --" ^ l
                in print (first_part ^ separation (size first_part) ^ desc ^ "\n")
                end
    in
        print "Scam-V Usage:\n\n";
        List.map print_entry opt_table;
        print ("\ngenerator arg should be one of: rand, prefetch_strides, qc, slice, file, list, binary, llvm\n");
        print ("\nobs_model arg should be one of: mem_address_pc, mem_address_pc_lspc, cache_tag_index, cache_tag_only, cache_index_only, cache_tag_index_pc, cache_tag_index_part, cache_tag_index_part_page, cache_speculation, cache_speculation_idx, cache_speculation_first, cache_straightline, cache_st2ld_bypass, pc_only, empty, rfc, silent_store, mul\n");
        print ("\nrefined_obs_model arg is like obs_model\n");
        print ("\nobs_projection is an observation id as a number\n");
        print ("\nhw_obs_model arg should be one of: hw_cache_tag_index, hw_cache_index_numvalid, hw_cache_tag_index_part, hw_cache_tag_index_part_page, hw_cycles\n");
        print ("\nDefaults are: " ^ PolyML.makestring default_cfg ^ "\n")
    end

fun scamv_getopt_config_go () =
    let val args = String.tokens Char.isSpace (get_script_args ());
        exception ArgNotFound

        fun extract_config [] = (NONE, [])
          | extract_config ("--config" :: path :: ts) = (SOME path, ts)
          | extract_config ("--config" :: []) = raise ArgNotFound
          | extract_config (tok :: ts) =
              let val (found, rest) = extract_config ts
              in (found, tok :: rest)
              end

        val (config_file_o, remaining_args) =
            extract_config args

        val base_cfg =
            case config_file_o of
              NONE      => default_cfg
            | SOME file => load_config_file default_cfg file

        fun process_opt [] cfg = (cfg, [])
          | process_opt (tok::ts) cfg =
            if String.isPrefix "-" tok
            then
            (case opt_lookup tok opt_table of
                Arity1 (_,_,_,f) =>
                (case ts of
                     arg1 :: ts' =>
                     (f cfg arg1, ts')
                   | _  => raise ArgNotFound)
              | Arity0 (_,_,_,f) => (f cfg true, ts))
            else
                (cfg, ts)
        fun process_opts ts cfg =
            let val (cfg', rs) = process_opt ts cfg
            in case rs of
                   [] => cfg'
                 | _ => process_opts rs cfg'
            end
    in
        (process_opts remaining_args base_cfg
         handle ArgNotFound =>
                (print_scamv_opt_usage ();
                 raise ERR "scamv_getopt_config"
                       "missing argument in command-line option")
              | OptNotFound str =>
                (print_scamv_opt_usage ();
                 raise ERR "scamv_getopt_config"
                       ("unrecognized command-line option " ^ str))
              | Bind =>
                (print_scamv_opt_usage ();
                raise ERR "scamv_getopt_config" "parse error in command-line options"))
    end

fun memo f =
    let
        val r = ref (NONE : scamv_config option);
    in
        fn () =>
           case !r of
               NONE => let val v = f ();
                       in (r := SOME v; v) end
              | SOME v => v
    end

val scamv_getopt_config = memo scamv_getopt_config_go;

end
