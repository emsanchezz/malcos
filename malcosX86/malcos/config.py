# File: malcos/config.py
"""
Extended configuration class that adds synthesis-specific options.
"""

from typing import Dict, List
from unicorn.x86_const import *
from .revizor.config import Conf  # Import the original Conf class from .revizor

# Inherit from Conf class to extend its functionality
class MalcosConfig(Conf):
    # ==============================================================================================
    # Important maps
    register_map = {
                "AL": "RAX",
                "AH": "RAX",
                "AX": "RAX",
                "EAX": "RAX",
                "RAX": "RAX",
                "BL": "RBX",
                "BH": "RBX",
                "BX": "RBX",
                "EBX": "RBX",
                "RBX": "RBX",
                "CL": "RCX",
                "CH": "RCX",
                "CX": "RCX",
                "ECX": "RCX",
                "RCX": "RCX",
                "DL": "RDX",
                "DH": "RDX",
                "DX": "RDX",
                "EDX": "RDX",
                "RDX": "RDX",
                "SIL": "RSI",
                "SI": "RSI",
                "ESI": "RSI",
                "RSI": "RSI",
                "DIL": "RDI",
                "DI": "RDI",
                "EDI": "RDI",
                "RDI": "RDI",
                "RIP": "PC"
            }

    OPtypes_map = {
                "RegisterOp":1,
                "ImmediateOp":3,
                "MemoryOp":2,
            }
    
    OPaccess_map = {
                "": 0,
                "NONE": 0,
                "READ": 21,
                "WRITE": 22,
                "COND_WRITE": 22,
                "READ_WRITE": 23
            }
    
    # ==============================================================================================
    # Registers.
    registers = {
        UC_X86_REG_RAX: 'rax',          # 64b a extended: General purpose reg
        UC_X86_REG_RBX: 'rbx',          # 64b b extended: General purpose reg
        UC_X86_REG_RCX: 'rcx',          # 64b c extended: General purpose reg
        UC_X86_REG_RDI: 'rdi',          # 64b destination index: General purpose reg
        UC_X86_REG_RDX: 'rdx',          # 64b d extended: General purpose reg
        UC_X86_REG_RSI: 'rsi',          # 64b source index: General purpose reg
        UC_X86_REG_EFLAGS: 'eflags',    # 32b status register: current state of CPU
        UC_X86_REG_RIP: 'pc',           # 64b instruction pointer: next instruction to execute
        UC_X86_REG_R14: 'r14',  # 64b general purpose reg 14
    }
    
    # ==============================================================================================
    # Revizor post-processing options
    enabled_passes = {
    "enable_instruction_pass": True,
    "enable_simplification_pass": True,
    "enable_nop_pass": True,
    "enable_constant_pass": True,
    "enable_mask_pass": True,
    "enable_label_pass": True,
    "enable_fence_pass": True,
    "enable_input_seq_pass": True,
    "enable_input_diff_pass": True,
    "enable_source_analysis": True,
    "enable_comment_pass": True,
    }
    
    # ==============================================================================================
    # Architectural executor
    enable_arch_mismatch: bool = False

    # ==============================================================================================
    # Synthesis options
    contract_target: List = []
    """ Contract that acts as the attacker """
    contract_cand: List = []
    """ Contract that is refined by MALCOS """
    contract_cand_list: List = []
    """ List of contracts that are refined by MALCOS - used when resetting the contract """
    core_file = './src/MALCOS/core-fast.rkt'
    """ File that contains the core of the refiner """
    synth_depth = 2
    or_depth = 1
    positive_examples = 0
    random_positive_examples = 0
    """ Options for the refiner """
    reset_cand_limit = 100
    """ Number of programs to run before resetting the candidate """
    input_diff_mode = "copy"
    """ How the differential input minimization removes the differences between the two inputs of a
    counterexample: "copy" copies values from the first input into the second one (the values stay
    the ones of the original run); "zero" first zeroes them in both inputs (Revizor's original pass),
    which creates values that did not occur in the run """
    refine_timeout = 900
    """ Time budget (seconds) for one refinement: all the per-instruction solver queries run in
    parallel and the ones still running when it expires are killed (counted as timeouts) """
    refine_max_procs = 1
    """ Maximum number of solver (Racket) processes running in parallel per MALCOS instance;
    0 = number of CPUs. Kept low because several contracts are usually run at the same time """
    
    # Validation set
    tc_validation_set_dir = ""
    """ Directory containing the test case validation set """
    
    log_file: str = "execution-times.log"
    """ log_file: """
    
    # Extend the option values dictionary from the base Conf class
    _option_values: Dict[str, List] = {
        **Conf._option_values,  # Inherit existing options from the parent class
    }
    _option_values["executor"] = ["x86-intel", "x86-amd", "contract_executor"]
    _option_values["contract_observation_clause"] = [
            "none", "l1d", "pc", "memory", "ct", "loads+stores+pc", "ct-nonspecstore", "ctr",
            "arch", "tct", "tcto", "param"
        ]
    _option_values["arch_executor"] = ["x86-64-intel", "x86-64-amd"]
    _option_values["analyser"] = ["bitmaps", "sets", "mwu", "chi2", "synth"]
    _option_values["input_diff_mode"] = ["copy", "zero"]

    def __init__(self) -> None:
        # Initialize the extended configuration class by calling the parent constructor
        super().__init__()
    
    def map_reg(self, i: int):
        regs = [UC_X86_REG_RAX, UC_X86_REG_RBX, UC_X86_REG_RCX,
                UC_X86_REG_RDI, UC_X86_REG_RDX, UC_X86_REG_RSI, UC_X86_REG_EFLAGS, UC_X86_REG_RIP, UC_X86_REG_R14]
        return regs[i]

MALCOS_CONF = MalcosConfig()
