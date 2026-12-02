from __future__ import annotations
from typing import List, ByteString, Dict, NamedTuple

from .revizor.tc_components.test_case_code import TestCaseProgram
from .revizor.tc_components.instruction import Instruction
from .revizor.model_unicorn.taint_tracker import UnicornTaintTracker

class SynthTestCase(TestCaseProgram):
    instructions_map: Dict[int, str]
    asm_map: Dict[int, int]
    opcode_map: Dict[int, Instruction]
    mem_use: Dict[int, Instruction]
    opAccess: Dict[int, Instruction]
    opType: Dict[int, Instruction]
    reg_use: Dict[int, Instruction]
    
    num_prologue_instructions: int = 0
    faulty_pte: PageTableModifier
    
    def __init__(self, seed: int, *args, **kwargs) -> None:
        super().__init__(seed, *args, **kwargs)
        
        self.instructions_map = {}
        self.asm_map = {}
        self.opcode_map = {}
        self.mem_use = {}
        self.opAccess = {}
        self.opType = {}
        self.reg_use = {}
        
        self.faulty_pte = PageTableModifier()
        
    @classmethod
    def from_test_case(cls, test_case: TestCaseProgram) -> "SynthTestCase":
        # Create a new SynthTestCase instance
        new_instance = cls(test_case.generator_seed)
        
        # Copy attributes from the existing TestCase
        for attr, value in test_case.__dict__.items():
            setattr(new_instance, attr, value)
        
        # Return the new instance
        return new_instance
    
class PageTableModifier(NamedTuple):
    mask_set: int = 0x0
    mask_clear: int = 0xffffffffffffffff
        
class Observation:
    val: int

    def __init__(self, val) -> None:
        self.val = val

    def __eq__(self, other):
        if (isinstance(other, Observation)):
            return self.val == other.val
        return False
    
class ArchState:
    # None of the below needed to be ByteString, as
    # Rosette interprets them directly from integers.
    regs: Dict[int, int]
    mems: Dict[int, int]
    post_regs: Dict[int, int]
    pc: int = None
    opcode: int = None

    def __init__(self) -> None:
        self.regs = {}
        self.mems = {}
        self.post_regs = {}

Observations = List[Observation]

class Run:
    id: int
    inputs: List[int]
    mem_instrs: List[Instruction]
    opcodes: List[ByteString]
    archstates: List[ArchState]
    observations: List[Observations]

    def __init__(self) -> None:
        self.inputs = []
        self.mem_instrs = []
        self.opcodes = []
        self.archstates = []
        self.observations = []

    def match_observation(self, obs1: Observation, obs2: Observation) -> bool:
        pass
  
class SynthInstruction(Instruction):
    def __init__(self, name: str, opcode: int, is_instrumentation=False, category="", control_flow=False):
        super().__init__(name, is_instrumentation, category, control_flow)
        self.opcode = opcode

  
class ParametricTaintTrackerInterface(UnicornTaintTracker):

    def taint_expression(self, expr: Expr, pred_holds: bool = True):
        pass

    def taint_predicate(self, pred: Pred):
        pass

    def taint_bitstring(self, bs: Bs):
        pass