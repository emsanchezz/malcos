"""
File: Configuration factory
"""
from typing import Dict, Tuple, Type, Optional, List

from .revizor.config import CONF, ConfigException
from .revizor.x86 import x86_fuzzer

from .revizor import input_generator, analyser, executor, fuzzer, model
from .revizor.factory import _TARGET_DESC, _SPECULATORS, _get_exec_clause_name, FactoryException, _TRACERS, _ELF_PARSERS, _ASM_PARSERS, _GENERATORS
from .revizor.model_unicorn import tracer, speculator_abc, speculators_basic, \
    speculators_fault, speculators_vs, interpreter, model as uc_model
from .revizor.isa_spec import InstructionSet
from .revizor.generator import CodeGenerator


from .parser import *
from . import executor as malcos_executor
from .model import PARAMETRICTracer
from .x86.x86_model import X86ParametricTaintTracker
from .revizor.model_unicorn.taint_tracker import UnicornTaintTracker
from . import fuzzer
from .x86.x86_generator import X86Generator
from .analyser import MalcosAnalyser


CONTRACT_EXECUTORS = {
    'x86-64': malcos_executor.ContractExecutor,
}

_TRACERS: Dict[str, Type[tracer.UnicornTracer]] = {
    "none": tracer.NoneTracer,
    "l1d": tracer.L1DTracer,
    "pc": tracer.PCTracer,
    "memory": tracer.MemoryTracer,
    "ct": tracer.CTTracer,
    "loads+stores+pc": tracer.CTTracer,
    "ct-nonspecstore": tracer.CTNonSpecStoreTracer,
    "arch": tracer.ArchTracer,
    "tct": tracer.TruncatedCTTracer,
    "tcto": tracer.TruncatedCTWithOverflowsTracer,
    "ct-ni": tracer.ActorNITracer,
    "param": PARAMETRICTracer,
}

_GENERATORS: Dict[str, Type[CodeGenerator]] = {
    "x86-64": X86Generator,
}

_ANALYZERS: Dict[str, Type[analyser.Analyser]] = {
    'bitmaps': analyser.MergedBitmapAnalyser,
    'sets': analyser.SetAnalyser,
    'mwu': analyser.MWUAnalyser,
    'chi2': analyser.ChiSquaredAnalyser,
    'synth': MalcosAnalyser
}

class Factory():
    @staticmethod
    def get_executor(enable_mismatch_check_mode: bool = False) -> executor.Executor:
        return Factory._get_from_config(CONTRACT_EXECUTORS, 'x86-64', "contract_executor", enable_mismatch_check_mode)
    
    @staticmethod
    def get_model(bases: Tuple[int, int], enable_mismatch_check_mode: bool = False) -> model.Model:
        """ Construct a model based on the configuration options in the CONF object. """

        if CONF.instruction_set != "x86-64":
            raise ConfigException("ERROR: unknown value of `instruction_set` configuration option")

        target_desc = _TARGET_DESC[CONF.instruction_set]()
        tracer_cls = _TRACERS[CONF.contract_observation_clause]
        speculator_cls = _SPECULATORS[_get_exec_clause_name()]
        interpreter_cls = interpreter.X86ExtraInterpreter
        # the parametric tracer needs the taint tracker that understands its contract clauses
        taint_tracker_cls = X86ParametricTaintTracker \
            if CONF.contract_observation_clause == "param" else UnicornTaintTracker
        model_ = uc_model.X86UnicornModel(bases, target_desc, speculator_cls, tracer_cls,
                                        interpreter_cls, enable_mismatch_check_mode,
                                        taint_tracker_cls)
        # Set contract here.
        parser = Parser()
        model_.contract = [parser.parse(s) for s in CONF.contract_cand] if CONF.contract_cand else []
                
        return model_
            
    @staticmethod   
    def _get_from_config(options: Dict, key: str, conf_option_name: str, *args):
        GenCls = options.get(key, None)
        if GenCls:
            return GenCls(*args)

        raise ConfigException(
            f"ERROR: unknown value `{key}` of `{conf_option_name}` configuration option.\n"
            "  Available options are:\n  - " + "\n  - ".join(options.keys()))
    
    def get_program_generator(seed: int, instruction_set: InstructionSet) -> CodeGenerator:
        """
        Produce a ProgramGenerator object based on the configuration options in the CONF object.
        """
        key: str = CONF.instruction_set
        target_desc = _TARGET_DESC[key]()
        elf_parser = _ELF_PARSERS[key](target_desc)
        asm_parser = _ASM_PARSERS[key](instruction_set, target_desc)
        generator = _GENERATORS[key](seed, instruction_set, target_desc, asm_parser, elf_parser)
        return generator
    
    def get_analyser() -> analyser.Analyser:
        """ Construct an analyser based on the configuration options in the CONF object. """
        key: str = CONF.analyser
        if key not in _ANALYZERS:
            raise FactoryException(_ANALYZERS, key, "analyser")
        return _ANALYZERS[key]()
                
    # ==================================================================================================
    # Fuzzer Construction
    # ==================================================================================================
    def get_fuzzer(instruction_set_path: str, working_directory: str, existing_test_case: str,
                input_paths: Optional[List[str]]) -> fuzzer.SynthFuzzer:
        """ Construct a fuzzer based on the configuration options in the CONF object. """

        if CONF.fuzzer == "architectural":
            if CONF.instruction_set == "x86-64":
                return x86_fuzzer.X86ArchitecturalFuzzer(instruction_set_path, working_directory,
                                                        existing_test_case, input_paths)
            raise ConfigException("ERROR: unknown value of `instruction_set` configuration option")
        if CONF.fuzzer == "archdiff":
            if CONF.instruction_set == "x86-64":
                return x86_fuzzer.X86ArchDiffFuzzer(instruction_set_path, working_directory,
                                                    existing_test_case, input_paths)
            raise ConfigException("ERROR: unknown value of `instruction_set` configuration option")
        if CONF.fuzzer == "basic":
            if CONF.instruction_set == "x86-64":
                return x86_fuzzer.X86Fuzzer(instruction_set_path, working_directory, existing_test_case,
                                            input_paths)
            raise ConfigException("ERROR: unknown value of `instruction_set` configuration option")
        raise ConfigException("ERROR: unknown value of `fuzzer` configuration option")
