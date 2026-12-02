""" File: Abstract interfaces for minimization passes and common functionality.

Copyright (C) Microsoft Corporation
SPDX-License-Identifier: MIT
"""
from __future__ import annotations

import abc
import tempfile
from typing import TYPE_CHECKING, List, Final, Dict
import re

from ..config import CONF
from ..x86.x86_elf_parser import _ObjdumpOutputParser
from ..tc_components.instruction import FlagsOp, RegisterOp

from iced_x86 import *
from subprocess import run
import sys, os
sys.path.append(os.path.abspath(os.path.join(os.path.dirname(__file__), "../../../../../..")))
from malcos.interfaces import SynthTestCase


if TYPE_CHECKING:
    from ..fuzzer import Fuzzer
    from ..isa_spec import InstructionSet
    from ..tc_components.test_case_code import TestCaseProgram
    from ..tc_components.test_case_data import InputData
    from .progress_printer import ProgressPrinter



def implicit_operand_access(operand, reg_use_access: Dict[str, str]) -> str:
    """
    Access of an implicit operand. For registers it comes from the ISA spec (src/dest): iced reports
    the registers an instruction uses by the register actually read/written, e.g., for
    `imul dword ptr [r14 + rdx]` it reports RDX:READ (address), RDX:WRITE (the zero-extended EDX
    write), EAX:READ and RAX:WRITE, so a lookup by the operand name (EAX, EDX) gives READ for a
    READ_WRITE operand and nothing for a WRITE one, and the 8/16/32/64-bit forms of the same
    instruction end up with different access signatures
    """
    if isinstance(operand, RegisterOp):
        src, dest = getattr(operand, 'src', False), getattr(operand, 'dest', False)
        if src and dest:
            return 'READ_WRITE'
        if dest:
            return 'WRITE'
        if src:
            return 'READ'
        return 'None'
    return reg_use_access.get(operand.value.upper(), 'None')

class BaseMinimizationPass(abc.ABC):
    """ Base class for all minimization passes. Provides common functionality """
    name: str = ""
    _fuzzer: Final[Fuzzer]
    _instruction_set_spec: Final[InstructionSet]
    _progress: Final[ProgressPrinter]
    _ignore_list: List[int]

    def __init__(self, fuzzer: Fuzzer, instruction_set_spec: InstructionSet,
                 progress: ProgressPrinter):
        self._fuzzer = fuzzer
        self._instruction_set_spec = instruction_set_spec
        self._progress = progress
        self._ignore_list = []

    def set_ignore_list(self, ignore_list: List[int]) -> None:
        """ Set the list of input IDs to ignore """
        self._ignore_list = ignore_list

    def _get_test_case_from_instructions(self,
                                         instructions: List[str],
                                         path: str = "") -> TestCaseProgram:
        """
        Create a test case object from a list of instructions.
        The test case is stored in a file at the given path.
        :param instructions: List of instructions
        :param path: Path to store the test case; if empty, a temporary file is created
        :return: Test case object
        """
        # create a temporary file if no path is given
        if not path:
            temp_dir = "/tmp/rvzr_minimize" + f"/{self._fuzzer._work_dir.split('/')[-1]}"
            os.makedirs(temp_dir, exist_ok=True)  # Ensure the directory exists

            with tempfile.NamedTemporaryFile(dir=temp_dir, delete=False) as fp:
                path = fp.name 
        # print(path)

        # write the instructions to the file
        with open(path, "w+") as f:
            for line in instructions:
                f.write(line)
        tc = self._fuzzer.asm_parser.parse_file(path, self._fuzzer.generator,
                                                self._fuzzer.elf_parser)
        
        tc = SynthTestCase.from_test_case(tc)
        data_main_bin_file = tc._asm_path.replace(".asm", "_small_.o")
        tc = self.map_addresses(tc, tc._obj.obj_path, data_main_bin_file)    
        return tc

    def _check_for_violation(self, test_case: TestCaseProgram, inputs: List[InputData],
                             local_ignore_list: List[int]) -> bool:
        """
        Check if the test case triggers the violation.
        :param test_case: The test case to check
        :param inputs: List of inputs to use for verification
        :param ignore_list: List of input IDs to ignore
        :return: True if the violation is triggered, False otherwise
        """
        for _ in range(CONF.minimizer_retries):
            violation = self._fuzzer.fuzzing_round(test_case, inputs, local_ignore_list)
            if violation is not None:
                return True
        return False
    
    ## private methods
    def map_addresses(self, test_case: TestCaseProgram, bin_file: str, data_main_bin_file: str) -> None:
        # get a list of relative instruction addresses
        dump = run(
            f"objcopy --only-section=.data.main -O binary {bin_file} {data_main_bin_file}",
            shell=True,
            check=True,
            capture_output=True)
        
        # get a list of relative instruction addresses
        dump = run(
            f"objdump --no-show-raw-insn -D -M intel -b binary -m i386:x86-64 {data_main_bin_file} "
            "| awk '/ [0-9a-f]+:/{print $1}'",
            shell=True,
            check=True,
            capture_output=True)
        _address_list = [int(addr[:-1], 16) for addr in dump.stdout.decode().split("\n") if addr]

        address_list = _ObjdumpOutputParser().parse(bin_file)
        assert address_list['main'] == _address_list
        
        with open(data_main_bin_file, "rb") as f:
            bin_file_contents = f.read()
        
        with open(test_case.asm_path(), "r") as f:
            instructions = f.readlines()

        decoder = Decoder(64, bin_file_contents)

        info_factory = InstructionInfoFactory()

        for instruction in decoder:
            info = info_factory.info(instruction)
            # Save instruction pointer mapped to actual instruction in test case.
            # E.g., 3 --> jmp short 5.
            # print(f"[x86_generator] TEST MAPPING: {instruction.ip} --> {str(instruction)}")
            opcode = instruction.op_code()
            # print(f"[x86_generator] Instruction: {instruction} Opcode: {opcode.op_code_string}")
            # address_list.append(instruction.ip)
            test_case.instructions_map[instruction.ip] = str(instruction)
            # test_case.opcode_map[instruction.ip] = str(opcode.op_code_string)
            test_case.opcode_map[instruction.ip] = instruction.mnemonic
            #     # operand = instruction.op_kind(i)
            #     # print(f"[x86_generator] instr op: {operand}")
            #     operand_str = formatter.format_operand(instruction, i)
            #     print(f"[x86_generator] instr op: {operand_str}")

            if info.used_memory():
                for mem_info in info.used_memory():
                    test_case.mem_use[instruction.ip] = self.used_mem_to_string(mem_info)
                    # print(f"    Read or Write: {self.op_access_to_string(mem_info.access)}")
                    # test_case.mem_use[instruction.ip] = self.op_access_to_string(mem_info.access)
                    # print(f"    Used mem: {self.used_mem_to_string(mem_info)}")
            else:
                test_case.mem_use[instruction.ip] = 'None'

            opAccess_value = []
            for i in range(instruction.op_count):
                opAccess_value.append(self.op_access_to_string(info.op_access(i)))
                # print(f"Instruction IP: {instruction.ip}    Op{i}Access: {self.op_access_to_string(info.op_access(i))}")
            test_case.opAccess[instruction.ip] = opAccess_value

            opType_value = []
            for i in range(opcode.op_count):
                opType_value.append(self.op_code_operand_kind_to_string(opcode.op_kind(i)))
                # print(f"    Op{i}: {self.op_code_operand_kind_to_string(opcode.op_kind(i))}")
            test_case.opType[instruction.ip] = opType_value

            reg_value = []
            for reg_info in info.used_registers():
                if reg_info.register == 67:
                    continue
                reg_value.append(self.used_reg_to_string(reg_info))
                # opAccess_value.append(self.op_access_to_string(reg_info.access))
                # print(f"Instruction IP: {instruction.ip}   Used reg: {self.used_reg_to_string(reg_info)}")
            test_case.reg_use[instruction.ip] = reg_value

        # connect them with instructions in the test case
        address_map: Dict[int, Instruction] = {}
        counter = test_case.num_prologue_instructions
        if len(test_case._sections) > 1:
            print("More than one section in the test case")
        for func in test_case._sections[0]._functions:
            for bb in func:
                for inst in list(bb) + bb.terminators:
                    address = address_list['main'][counter]
                    address_map[address] = inst
                    address_map[address].opcode = test_case.opcode_map[address]
                    if len(test_case.opAccess[address]) > 0:
                        if test_case.opAccess[address][0] == "NONE":
                            for idx, operand in enumerate(address_map[address].operands):
                                operand.access = 'None'
                        
                        else:   
                            if len(address_map[address].operands) == len(test_case.opAccess[address]):
                                for idx, operand in enumerate(address_map[address].operands):
                                    operand.access = test_case.opAccess[address][idx]
                                
                                for operand in address_map[address].implicit_operands:
                                    mapping = {item.split(':')[0]: item.split(':')[1] for item in test_case.reg_use[address]}
                                    operand.access = implicit_operand_access(operand, mapping)
                            else:
                                if len([op for op in address_map[address].implicit_operands if not isinstance(op, FlagsOp)]) == len(test_case.opAccess[address]):
                                    for operand in address_map[address].implicit_operands:
                                        mapping = {item.split(':')[0]: item.split(':')[1] for item in test_case.reg_use[address]}
                                        operand.access = implicit_operand_access(operand, mapping)
                    
                    counter += 1
        test_case.address_map = address_map
        
        test_case = self.mapping_instructions(instructions, test_case)
        
        return test_case
    
    def mapping_instructions(self, instructions, test_case):
        is_first_instruction = True
        mapped = False
        last_index = 0
        
        def normalize_instruction(instr):
            # Remove comments
            instr = re.sub(r'#.*', '', instr).strip()
            
            if instr.startswith('.macro'):
                instr = instr.split(":", 1)[-1].strip()
            
            # Remove '?word ptr' cases (e.g., qword ptr, dword ptr)
            instr = re.sub(r'\b[a-zA-Z]word ptr\b', '', instr).strip()
            
            # Convert binary numbers to hexadecimal format, if any
            instr = re.sub(r'0b[01]+', lambda match: hex(int(match.group(), 2))[2:].upper() + 'h', instr)

            # Remove 'x' from hex literals (e.g., 0xff -> 0FFh)
            instr = re.sub(r'0x([0-9a-fA-F]+)', lambda match: '0' + match.group(1).upper() + 'h', instr)

            def hex_to_dec(match):
                hex_value = match.group(1)                    
                if hex_value[-1] not in "0123456789":  
                    return match.group(0)  # Skip if it's an address like 0FFh
                return str(int(hex_value, 16))  # Convert to decimal

            instr = re.sub(r'\b([0-9A-F]+)h\b', hex_to_dec, instr)
            
            # Normalize the hexadecimal format (remove 'h' for comparison)
            instr = instr.replace('h', '')
            
            return instr
        
        for key, value in test_case.instructions_map.items():
            normalized_value = normalize_instruction(value)
            if is_first_instruction:
                if normalized_value.replace(' ', '') != 'nop[rax+0FF]':
                    print(f"[ERROR] {key} -> {normalized_value} (first instruction)")
                is_first_instruction = False    
                    
            mapped = False     
            for index in range(last_index, len(instructions)): 
                instr = instructions[index]
                if not instr.startswith('.macro') and instr.startswith('.'): # labels
                    continue # labels

                normalized_instr = normalize_instruction(instr)
                
                if normalized_instr.replace(' ', '').upper() == normalized_value.replace(' ', '').upper():
                    test_case.asm_map[key] = index
                    mapped = True
                    last_index = index+1
                    break
                
                if normalized_value.startswith('jmp') and normalized_instr.startswith('jmp'):
                    test_case.asm_map[key] = index
                    mapped = True
                    last_index = index+1
                    break
                
            if mapped:
                continue
        
        return test_case
    
    def used_mem_to_string(self, mem_info: UsedMemory) -> str:
        sb = "[" + self.register_to_string(mem_info.segment) + ":"
        need_plus = mem_info.base != Register.NONE
        if need_plus:
            sb += self.register_to_string(mem_info.base)
        if mem_info.index != Register.NONE:
            if need_plus:
                sb += "+"
            need_plus = True
            sb += self.register_to_string(mem_info.index)
            if mem_info.scale != 1:
                sb += "*" + str(mem_info.scale)
        if mem_info.displacement != 0 or not need_plus:
            if need_plus:
                sb += "+"
            sb += f"0x{mem_info.displacement:X}"
        sb += ";" + self.op_access_to_string(mem_info.access) + "]"
        return sb
    
    def create_enum_dict(self, module: ModuleType) -> Dict[int, str]:
        return {module.__dict__[key]:key for key in module.__dict__ if isinstance(module.__dict__[key], int)}

    def register_to_string(self, value: Register_) -> str:
        REGISTER_TO_STRING: Dict[Register_, str] = self.create_enum_dict(Register)
        s = REGISTER_TO_STRING.get(value)
        if s is None:
            return str(value) + " /*Register enum*/"
        return s
    
    def used_reg_to_string(self, reg_info: UsedRegister) -> str:
        return self.register_to_string(reg_info.register) + ":" + self.op_access_to_string(reg_info.access)

    def op_code_operand_kind_to_string(self, value: OpCodeOperandKind_) -> str:
        OP_CODE_OPERAND_KIND_TO_STRING: Dict[OpCodeOperandKind_, str] = self.create_enum_dict(OpCodeOperandKind)
        s = OP_CODE_OPERAND_KIND_TO_STRING.get(value)
        if s is None:
            return str(value) + " /*OpCodeOperandKind enum*/"
        return s
    
    def op_access_to_string(self, value: OpAccess_) -> str:
        OP_ACCESS_TO_STRING: Dict[OpAccess_, str] = self.create_enum_dict(OpAccess)
        s = OP_ACCESS_TO_STRING.get(value)
        if s is None:
            return str(value) + " /*OpAccess enum*/"
        return s
