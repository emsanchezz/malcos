#!/usr/bin/env python3

import sys
import json
import argparse
from capstone import *
from capstone.arm64 import *
from elftools.elf.elffile import ELFFile


ARM64_SFT_TYPES = {
        ARM64_SFT_LSL: "lsl",
        ARM64_SFT_MSL: "msl",
        ARM64_SFT_LSR: "lsr",
        ARM64_SFT_ASR: "asr",
        ARM64_SFT_ROR: "ror",
    }

ARM64_EXT_TYPES = {
        ARM64_EXT_UXTW: "uxtw",
        ARM64_EXT_UXTX: "uxtx",
        ARM64_EXT_SXTW: "sxtw",
        ARM64_EXT_SXTX: "sxtx",
    }


def parse_args():
    parser = argparse.ArgumentParser()
    parser.add_argument("binfilename", help="Binary path name", type=str)
    parser.add_argument("output", help="Output JSON file")
    parser.add_argument("--arch", default="arm64", help="Architecture to disassemble (default: arm64)")
    return parser.parse_args()


def extract_text_section(binary_path):
    with open(binary_path, "rb") as f:
        elf = ELFFile(f)
        text_section = elf.get_section_by_name('.text')
        if text_section is None:
            raise ValueError(".text section not found in the binary")
        code = text_section.data()
        addr = text_section.header["sh_addr"]
    return code, addr


def disassemble_arm64(code, addr):
    md = Cs(CS_ARCH_ARM64, CS_MODE_LITTLE_ENDIAN)
    md.detail = True

    instructions = []

    for instr in md.disasm(code, addr):
        instr_dict = {
            "address": instr.address,
            "instr_id" : instr.id,
            "mnemonic": instr.mnemonic,
            "op_str": instr.op_str,
            "operands": []
        }

        for op in instr.operands:
            op_info = {
                "type": op.type,
                "access": op.access
            }

            if op.type == ARM64_OP_REG:
                op_info["reg"] = instr.reg_name(op.reg)

            elif op.type == ARM64_OP_IMM:
                imm = op.imm
                # dirty conversion: signed immediate to unsigned
                if imm < 0:
                    if len(instr.operands) > 0:
                        dest_operand = instr.operands[0]
                        if dest_operand.type == ARM64_OP_REG:
                            reg_name = instr.reg_name(dest_operand.reg)
                            if reg_name.startswith('w'):
                                reg_size = 32
                            elif reg_name.startswith('x'):
                                reg_size = 64
                            else:
                                raise ValueError(f"Unknown register size of {reg_name}")
                            imm += (1 << reg_size)

                op_info["imm"] = imm

            elif op.type == ARM64_OP_MEM:
                mem_info = {
                    "base": instr.reg_name(op.mem.base) if op.mem.base else None,
                    "index": instr.reg_name(op.mem.index) if op.mem.index else None,
                    "disp": op.mem.disp
                }
                if hasattr(op.mem, 'shift') and op.mem.shift.type != ARM64_SFT_INVALID:
                    mem_info["shift"] = {
                        "type_id": op.mem.shift.type,
                        "type": ARM64_SFT_TYPES.get(op.mem.shift.type, f"unknown({op.mem.shift.type})"),
                        "value": op.mem.shift.value
                    }
                if hasattr(op.mem, "ext") and op.mem.ext != ARM64_EXT_INVALID:
                    mem_info["ext"] = {
                        "type_id": op.mem.ext,
                        "type": ARM64_EXT_TYPES.get(op.mem.ext, f"unknown({op.mem.ext})")
                    }
                op_info["mem"] = mem_info

            else:
                print(f"Warning: unhandled operand type {op.type} in instruction at 0x{instr.address:x}", file=sys.stderr)
                op_info["raw"] = str(op)

            instr_dict["operands"].append(op_info)

        instructions.append(instr_dict)

    return instructions


def disassemble(code, addr, arch="arm64"):
    if arch == "arm64":
        return disassemble_arm64(code, addr)
    else:
        raise ValueError(f"Unsupported architecture: {arch}")


def main():
    args = parse_args()
    code, addr = extract_text_section(args.binfilename)
    instructions = disassemble(code, addr, arch=args.arch)

    with open(args.output, "w") as f:
        json.dump(instructions, f, indent=4)


if __name__ == "__main__":
    main()

