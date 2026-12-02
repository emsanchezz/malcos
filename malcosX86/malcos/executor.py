"""
Parametric contract executor.
Purpose of this is to have a way to execute a test case
with a contract (and not need to run on a kernel).
"""
import numpy as np
from typing import List, Tuple

from .revizor.config import CONF
from .revizor.executor import Executor
from .revizor.model import Model
from .revizor.tc_components.test_case_code import TestCaseProgram
from .revizor.tc_components.test_case_data import InputData, InputTaint
from .revizor.traces import HTrace, CTrace, ArrayOfSamples

from .parser import *
from .interfaces import Run


class ContractExecutor(Executor):
    previous_num_inputs: int = 0
    feedback: List[int]
    contract_targ: Model

    run1: Run
    run2: Run

    def __init__(self, enable_mismatch_check_mode=False):
        super().__init__()
        self.enable_mismatch_check_mode = enable_mismatch_check_mode
        self.contract_targ = self.initialize_contract_targ()
        
    def set_ignore_list(self, ignore_list: List[int]):
        """
        Sets a list of inputs IDs that should be ignored by the executor.
        The executor will executed the inputs with these IDs as normal (in case they are
        necessary for priming the uarch state), but their htraces will be set to zero

        :param ignore_list: a list of input IDs to ignore
        """
        self.ignore_list = set(ignore_list)

    def extend_ignore_list(self, ignore_list: List[int]):
        """
        Add a list of new inputs IDs to the current ignore list.

        :param ignore_list: a list of input IDs to add to the ignore list
        """
        if not hasattr(self, 'ignore_list'): # how did it work in revizor without initializing ignore_list?
            self.ignore_list = set()
        self.ignore_list.update(ignore_list)

    def initialize_contract_targ(self, enable_mismatch_check_mode=False):
        from .factory import Factory

        # Initialize the ContractExecutor with a base model and contract expressions.
        bases = self.read_base_addresses()
        self.contract_targ = Factory.get_model(bases)
        parser = Parser()
        self.contract_targ.contract = [parser.parse(s) for s in CONF.contract_target] if CONF.contract_target else []

        return self.contract_targ

    def load_test_case(self, test_case: TestCaseProgram):
        self.contract_targ.load_test_case(test_case)

    def trace_test_case(self, inputs: List[InputData], repetitions: int = 0) \
            -> List[HTrace]:

        traces = self.contract_targ.trace_test_case(inputs, repetitions)
        pfc_readings: np.ndarray = np.zeros(shape=(len(inputs), 3), dtype=int)
        self.feedback = pfc_readings.tolist()

        return traces
    
    def read_base_addresses(self):
        # Make a local dir for this since we shouldn't need to load the kernel module at all.
        with open('./malcosX86/malcos/pseudo_sys/print_sandbox_base', 'r') as f: 
            sandbox_base = f.readline()
        with open('./malcosX86/malcos/pseudo_sys/print_code_base', 'r') as f:
            code_base = f.readline()
        return int(sandbox_base, 16), int(code_base, 16)

    def get_last_feedback(self) -> List:
        return self.feedback
    
    def execute(self, input): 
        run = self.contract_targ.execute(input) 
        return run
