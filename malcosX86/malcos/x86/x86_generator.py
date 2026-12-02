from typing import List, Dict, Set, Optional, Tuple
from types import ModuleType
from subprocess import run
from iced_x86 import *
import re

from ..revizor.x86.x86_generator import X86Generator
from ..revizor.tc_components.instruction import Instruction, Operand, RegisterOp, FlagsOp, \
    MemoryOp, ImmediateOp, AgenOp, LabelOp, copy_op_with_flow_modification, \
    copy_inst_with_modification
from ..revizor.isa_spec import InstructionSet
from ..revizor.instruction_spec import OT, InstructionSpec
from ..revizor.tc_components.test_case_code import TestCaseProgram, BasicBlock, InstructionNode, \
    Function, CodeSection

class AsmParserException(Exception):

    def __init__(self, line_number, explanation):
        msg = "Could not parse line " + str(line_number + 1) + "\n  Reason: " + explanation
        super().__init__(msg)
        
def parser_assert(condition: bool, line_number: int, explanation: str):
    if not condition:
        raise AsmParserException(line_number, explanation)

class X86RandomGeneratorSynthesis(X86Generator):

    def __init__(self, instruction_set: InstructionSet, seed: int):
        super().__init__(instruction_set, seed)

    
    def map_addresses(self, test_case: TestCaseProgram, bin_file: str) -> None:
        # get a list of relative instruction addresses
        dump = run(
            f"objdump --no-show-raw-insn -D -M intel -b binary -m i386:x86-64 {bin_file} "
            "| awk '/ [0-9a-f]+:/{print $1}'",
            shell=True,
            check=True,
            capture_output=True)
        address_list = [int(addr[:-1], 16) for addr in dump.stdout.decode().split("\n") if addr]

        with open(bin_file, "rb") as f:
            bin_file_contents = f.read()

        decoder = Decoder(64, bin_file_contents)
        # info_factory = InstructionInfoFactory()

        info_factory = InstructionInfoFactory()

        # Get a list of relative instruction addresses.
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
        for func in test_case.functions:
            for bb in func:
                for inst in list(bb) + bb.terminators:
                    address = address_list[counter]
                    address_map[address] = inst
                    counter += 1

        # map prologue and epilogue to dummy instructions
        for address in address_list:
            if address not in address_map:
                address_map[address] = Instruction("UNMAPPED", True)

        # test_case.address_map = address_map
        
        return test_case
        
        # print(f"[+] instructions_map: {test_case.instructions_map}")
        # print(f"[+] address_map: {test_case.address_map}")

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

    # def memory_size_to_string(self, value: MemorySize_) -> str:
    #     MEMORY_SIZE_TO_STRING: Dict[MemorySize_, str] = self.create_enum_dict(MemorySize)
    #     s = MEMORY_SIZE_TO_STRING.get(value)
    #     if s is None:
    #         return str(value) + " /*MemorySize enum*/"
    #     return s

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

    def parse_line(self, line: str, line_num: int,
                   instruction_map: Dict[str, List[InstructionSpec]]) -> Instruction:
        line = line.upper()

        # get name and possible specs
        words = line.split()
        name = ""
        specs: List[InstructionSpec] = []
        for word in words:
            if word in self.asm_prefixes:
                name += word + " "
                continue

            # fix jump name
            if word in self.asm_synonyms:
                key = name + self.asm_synonyms[word]
            else:
                key = name + word
            specs = instruction_map.get(key, [])
            name += word
            break
        if not specs:
            raise AsmParserException(line_num, f"Unknown instruction {line}")

        # instrumentation?
        is_instrumentation = line.endswith("# INSTRUMENTATION")

        # remove comments
        if "#" in line:
            line = re.search(r"(.*)#.*", line).group(1).strip()  # type: ignore

        # extract operands
        operands_raw = line.removeprefix(name).split(",")
        if operands_raw == [""]:  # no operands
            operands_raw = []
        else:  # clean the operands
            operands_raw = [o.strip() for o in operands_raw]

        # find a matching spec
        matching_specs = []
        for spec_candidate in specs:
            if len(spec_candidate.operands) != len(operands_raw):
                continue

            match = True
            for op_id, op_raw in enumerate(operands_raw):
                op_spec = spec_candidate.operands[op_id]
                if op_raw[0] == ".":  # match label
                    if op_spec.type != OT.LABEL:
                        match = False
                        break
                    continue
                elif "[" in op_raw:  # match address
                    if op_spec.type not in [OT.AGEN, OT.MEM]:
                        match = False
                        break
                    access_size = op_raw.split()[0]  # match address size
                    parser_assert(access_size in self.memory_sizes, line_num,
                                  f"Pointer size must be declared explicitly in {line}")
                    if op_spec.width != self.memory_sizes[access_size]:
                        match = False
                        break
                    continue
                # match immediate value
                elif re.match(r"^-?[0-9]+$", op_raw) or \
                        re.match(r"^-?0X[0-9ABCDEF]+$", op_raw) or \
                        re.match(r"^-?0B[01]+$", op_raw) or \
                        re.match(r"^-?[0-9]+\ *[+-]\ *[0-9]+$", op_raw):
                    if op_spec.type != OT.IMM:
                        match = False
                        break
                    continue
                elif op_spec.type == OT.REG:
                    if op_raw not in self.target_desc.registers[op_spec.width]:
                        match = False
                        break
                    continue
                else:
                    match = False
            if match:
                matching_specs.append(spec_candidate)
        parser_assert(
            len(matching_specs) != 0, line_num, f"Could not find a matching spec for {line}")

        # we might find several matches if the instruction has a magic operand value
        if len(matching_specs) > 1:
            magic_value_specs = list(filter(lambda x: (x.has_magic_value), matching_specs))
            if magic_value_specs:
                matching_specs = magic_value_specs

        # at this point we should have only one spec, but even if we don't, all of them should
        # be equivalent. Just pick the first
        spec: InstructionSpec = matching_specs[0]

        # generate a corresponding Instruction
        inst = Instruction.from_spec(spec, is_instrumentation)
        op: Operand
        for op_id, op_raw in enumerate(operands_raw):
            op_spec = spec.operands[op_id]
            if op_spec.type == OT.REG:
                op = RegisterOp(op_raw, op_spec.width, op_spec.src, op_spec.dest, access= '') 
            elif op_spec.type == OT.MEM:
                address_match = re.search(r'\[(.*)\]', op_raw)
                parser_assert(address_match is not None, line_num, "Invalid memory address")
                address = address_match.group(1)  # type: ignore
                op = MemoryOp(address, op_spec.width, op_spec.src, op_spec.dest)
            elif op_spec.type == OT.IMM:
                op = ImmediateOp(op_raw, op_spec.width)
            elif op_spec.type == OT.LABEL:
                assert spec.control_flow
                op = LabelOp(op_raw)
            else:  # AGEN
                op = AgenOp(op_raw, op_spec.width)
            inst.operands.append(op)

        for op_spec in spec.implicit_operands:
            op = self.generate_operand(op_spec, inst)
            inst.implicit_operands.append(op)

        return inst
    
    