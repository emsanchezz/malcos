signature scamv_configLib =
sig
    type scamv_config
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

    val default_cfg : scamv_config
    val print_scamv_opt_usage : unit -> unit
    val scamv_getopt_config : unit -> scamv_config
end
