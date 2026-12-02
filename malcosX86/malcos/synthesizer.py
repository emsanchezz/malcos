"""
File: Synthesizing Orchestration
"""
from pathlib import Path
from datetime import datetime
from typing import List, Dict, Optional
from types import ModuleType
from iced_x86 import *
from subprocess import run
import os, shutil, glob, re, json, random
import pandas as pd

from .revizor.logs import FuzzLogger
from .revizor.tc_components.test_case_data import InputData
from .revizor.tc_components.test_case_code import TestCaseProgram
from .revizor.x86.x86_elf_parser import _ObjdumpOutputParser
from .revizor.traces import Violation, HTrace
from .revizor.fuzzer import _RoundManager
from .revizor.tc_components.instruction import FlagsOp
from .revizor.postprocessing.pass_abc import implicit_operand_access

from .config import MALCOS_CONF
from .factory import Factory
from .interfaces import SynthTestCase
from .postprocessor import ContractPostprocessor
from .cleaner import Cleaner
from .refiner import Refiner
from .contract_minimizer import ContractMinimizer

class _ProgramInputs:
    """ Inputs of the program currently being fuzzed. They are reused every time the program is re-run """
    program_seed: int
    inputs: List[InputData]
    boosted: Dict[int, List[InputData]]
    """ Boosted inputs per model nesting level. They have to be stored as well:
    the taints depend on the current contract """

    def __init__(self, program_seed: int, inputs: List[InputData]) -> None:
        self.program_seed = program_seed
        self.inputs = inputs
        self.boosted = {}

class Synthesizer:
    def __init__(self, args, exe_time):
        self.num_test_cases = args.num_test_cases
        self.num_inputs = args.num_inputs
        
        self.timeout = args.timeout
        self.nonstop = args.nonstop

        self.minimize = args.minimize
        self.data_minimize = args.data_minimize
        self.minimizing = False
        self.program_level_minimize = args.program_level_minimize
        
        self.positive_examples = MALCOS_CONF.positive_examples
        self.random_positive_examples = MALCOS_CONF.random_positive_examples
        self.counter_examples = args.counter_examples
        
        self.generalize = args.generalize
        self.program_level = args.program_level
        self.reset_cand = args.reset_cand
        self.no_synth = args.no_synth
        
        self.init_prog_gen_seed = MALCOS_CONF.program_generator_seed
        self.init_num_tc = args.num_test_cases
        
        self.testcase = args.testcase
        self.testcase_dir = args.testcase_dir
        
        self.config = args.config
        self.exe_time = exe_time
        
        self.contract_minimizer = args.contract_minimizer
        self.metric = 'None'
        self.update_tc = False
        self.start_time = None
        self._program_inputs: Optional[_ProgramInputs] = None
        # States (instructions) where the target distinguishes the current counterexample;
        # set by the postprocessor. None = synthesize every state
        self.divergence_states: Optional[List[int]] = None

    def initialize_modules(self, fuzzer):
        """ create main modules """
        fuzzer.executor = Factory.get_executor()
        fuzzer.model = Factory.get_model(fuzzer.executor.read_base_addresses())
        fuzzer.analyser = Factory.get_analyser()

        fuzzer.arch_executor = fuzzer.executor
        fuzzer.arch_model = fuzzer.model
    
    
    def rewrite_contract_clauses(self, working_directory: str) -> None:
        """Write a mapped view of the candidate clauses to candidate_contract.out without mutating the source."""
        candidate_path = Path(working_directory) / "candidate_contract.out"

        clauses = list(MALCOS_CONF.contract_cand)

        if not clauses:
            try:
                with open(candidate_path, "w", encoding="utf-8"):
                    pass
            except OSError:
                return
            return

        mapping_path = Path("./malcosX86/malcos/core_files/mappings.json")
        opcode_map: Dict[str, str] = {}
        type_map: Dict[int, str] = {}
        access_map: Dict[int, str] = {}

        if mapping_path.exists():
            try:
                with open(mapping_path, "r", encoding="utf-8") as mapping_file:
                    mapping_data = json.load(mapping_file)
                opcode_map = {value.lower(): key for key, value in mapping_data.get("opcode", {}).items()}
                type_map = {int(value): key for key, value in mapping_data.get("type", {}).items()}
                access_map = {int(value): key for key, value in mapping_data.get("access", {}).items()}
                registers_map = {int(value): key for key, value in mapping_data.get("registers", {}).items()}
            except (OSError, json.JSONDecodeError, ValueError):
                opcode_map = {}
                type_map = {}
                access_map = {}
                registers_map = {}

        opcode_pattern = re.compile(r'\(EQ \(OPCODE (\d+)\) \(BS \(bv #x([0-9a-fA-F]+) 64\)\)\)')
        type_pattern = re.compile(r'\(EQ \(OPERAND-TYPE (\d+)\) \(BS \(bv #x([0-9a-fA-F]+) 64\)\)\)')
        access_pattern = re.compile(r'\(EQ \(OPERAND-ACCESS (\d+)\) \(BS \(bv #x([0-9a-fA-F]+) 64\)\)\)')
        register_pattern = re.compile(r'\((POST-)?REG (\d+)\)')

        def normalize_hex(value: str) -> str:
            stripped = value.lower().lstrip('0')
            return stripped if stripped else '0'

        def replace_opcode(match: re.Match) -> str:
            clause_idx, raw_value = match.group(1), match.group(2)
            symbolic = opcode_map.get(normalize_hex(raw_value))
            if symbolic:
                return f"(EQ (OPCODE {clause_idx}) ({symbolic}))"
            return match.group(0)

        def replace_type(match: re.Match) -> str:
            operand_idx, raw_value = match.group(1), match.group(2)
            try:
                mapped_value = type_map.get(int(raw_value, 16))
            except ValueError:
                mapped_value = None
            if mapped_value:
                return f"(EQ (OPERAND-TYPE {operand_idx}) ({mapped_value}))"
            return match.group(0)

        def replace_access(match: re.Match) -> str:
            operand_idx, raw_value = match.group(1), match.group(2)
            try:
                mapped_value = access_map.get(int(raw_value[14:]))
            except ValueError:
                mapped_value = None
            if mapped_value:
                return f"(EQ (OPERAND-ACCESS {operand_idx}) ({mapped_value}))"
            return match.group(0)

        def replace_register(match: re.Match) -> str:
            prefix = match.group(1) or ""  
            reg_num = match.group(2)
            try:
                mapped_value = registers_map.get(int(reg_num))
            except (ValueError, KeyError):
                mapped_value = None
            if mapped_value:
                return f"({prefix}{mapped_value})"
            return match.group(0)

        rewritten_clauses = []
        for clause in clauses:
            rewritten = opcode_pattern.sub(replace_opcode, clause)
            rewritten = type_pattern.sub(replace_type, rewritten)
            rewritten = access_pattern.sub(replace_access, rewritten)
            rewritten = register_pattern.sub(replace_register, rewritten)
            rewritten_clauses.append(rewritten)

        try:
            with open(candidate_path, "w", encoding="utf-8") as candidate_file:
                for clause in rewritten_clauses:
                    candidate_file.write(f"{clause}\n")
        except OSError:
            return
               
    def _do_synthesis(self, instruction_set: str, working_directory: str, generate_tc) -> bool:
        if MALCOS_CONF.contract_cand:
            print(f"[+] Starting with candidate contract:\n {MALCOS_CONF.contract_cand}")
        else:
            print(f"[+] Starting with empty candidate contract")
        
        #initial seeds:
        self.org_prog_gen_seed = MALCOS_CONF.program_generator_seed
        prog_gen_seed = MALCOS_CONF.program_generator_seed
        input_gen_seed = MALCOS_CONF.input_gen_seed
        
        # Variables for synthesis
        count_fails = 0
        count_fails_limit = 1
        self.start_time = datetime.today()
        
        reset = False
            
        while True:            
            if reset == True:
                print(f"\n\nINFO: [postprocessor] Resetting contract...")
                prog_gen_seed = MALCOS_CONF.program_generator_seed
                contract_minimizer = ContractMinimizer(self, f"{working_directory}/all-cex", f"{working_directory}/cex", instruction_set, timestamp)
    
                # 1. Move all counterexamples to a separate directory
                contract_minimizer.move_counterexamples()
                
                # 2. Move current contract to the list and reset the contract
                MALCOS_CONF.contract_cand_list.append(MALCOS_CONF.contract_cand)
                log_out = working_directory + "/" + "contract-cand" + ".out"
                with open(log_out, 'a') as f:
                    for clause in MALCOS_CONF.contract_cand:
                        f.write(f"{clause}\n")
                MALCOS_CONF.contract_cand = []
                
                MALCOS_CONF.program_generator_seed = prog_gen_seed
                
                self.org_prog_gen_seed = fuzzer.generator._state
                self.num_test_cases = self.num_test_cases - index
                reset = False
            
            # ------------------------------------------- #
            # Checker:
            def detect_repetition(lst):
                n = len(lst)
                for length in range(1, n // 2 + 1):  
                    pattern = lst[-length:]  
                    count = 1  
                    for i in range(2, n // length + 1):  
                        if lst[-i * length : -(i - 1) * length] == pattern:
                            count += 1
                        else:
                            break  
                    if count >= 3: 
                        return length, count  
                return None, None  
            
            if MALCOS_CONF.contract_cand:
                if len(MALCOS_CONF.contract_cand) >= 2:  
                    repeat_length, repeat_count = detect_repetition(MALCOS_CONF.contract_cand)
                    if repeat_length and repeat_count >= 3:  
                        prog_gen_seed += 1
                        MALCOS_CONF.program_generator_seed = prog_gen_seed

            fuzzer = Factory.get_fuzzer(instruction_set,
                        working_directory, self.testcase, "")
            
            MALCOS_CONF.program_generator_seed = prog_gen_seed
            
            result = self.start_synth(
                fuzzer,
                False, 
                generate_tc
            ) 
            
            if result is None:
                break
            
            elif isinstance(result, tuple) and len(result) == 4:
                runs, timestamp, index, reset = result
                
                if runs is None:
                    if reset == True:
                        continue
                    else:
                        break
                        

                # ------------------------------------------- #
                # Refiner:
                prog_gen_seed = fuzzer.generator._state - 1
                input_gen_seed = MALCOS_CONF.input_gen_seed
                with self.exe_time.Timer('Clause refinement', self.exe_time):
                    prog_gen_seed, refined, count_fails, input_gen_seed = self.refiner_call(runs, timestamp, index, count_fails, prog_gen_seed, count_fails_limit, input_gen_seed, working_directory)                    
                MALCOS_CONF.program_generator_seed = prog_gen_seed
                
                if refined == False:
                    if count_fails >= count_fails_limit:
                        if reset == True:
                            if (fuzzer.generator._state - self.org_prog_gen_seed) >= MALCOS_CONF.reset_cand_limit:
                                reset = True
                        print("Unsat solution from Rosette. Moving to next case")
                        prog_gen_seed += 1
                        MALCOS_CONF.program_generator_seed = prog_gen_seed
                        violation_dir =  violation_dir = f"{working_directory}/cex"
                        if os.path.isdir(f"{violation_dir}/violation-{timestamp}"):
                            shutil.rmtree(f"{violation_dir}/violation-{timestamp}")
                        continue
                    else:
                        continue
                elif refined == True:
                    continue
        
        # ------------------------------------------- #
        # Postprocessor:
        if self.reset_cand:
            MALCOS_CONF.contract_cand_list.append(MALCOS_CONF.contract_cand)
            MALCOS_CONF.contract_cand = list(set(x for xs in MALCOS_CONF.contract_cand_list for x in xs))
        
        log_out = working_directory + "/" + "contract-cand" + ".out"
        with open(log_out, 'a') as f:
            for clause in MALCOS_CONF.contract_cand:
                f.write(f"{clause}\n")
        print("[+] Latest contract:")
        self.print_contract()
        
        with self.exe_time.Timer('Contract minimization', self.exe_time):
            if self.contract_minimizer and len(MALCOS_CONF.contract_cand) > 1:
                timestamp = datetime.today().strftime('%y%m%d-%H%M%S')
                print("[INFO] Minimizing the contract")
                MALCOS_CONF.contract_cand = list(dict.fromkeys(MALCOS_CONF.contract_cand))
                MALCOS_CONF.contract_cand = self.contract_minimizer_call(instruction_set, timestamp, working_directory)
            
            else:
                if not generate_tc:
                    log_out = working_directory + "/" + "final-sorted-contract" + ".out"
                    timestamp = datetime.today().strftime('%y%m%d-%H%M%S')
                    with open(log_out, 'a') as f:
                        f.write(f"Final contract at {timestamp}:\n")
                        for clause in MALCOS_CONF.contract_cand:
                            f.write(f'"{clause}"\n')
        
        print(f"Synthesis Finished at: {datetime.today()}")
        
        # cleanup directory
        for f in glob.glob(os.path.join(working_directory, 'theory*')) + glob.glob(os.path.join(working_directory, 'cleaner*')):
            os.remove(f)
            
        # cleanup tmp dir
        filename = os.path.basename(MALCOS_CONF._config_path)
        base_name = os.path.splitext(filename)[0]
        tmp_path = "/tmp/rvzr_minimize"

        if os.path.exists(tmp_path):
            pattern = os.path.join(tmp_path, base_name)
            
            for folder in glob.glob(pattern):
                if os.path.isdir(folder):
                    print(f"Removing folder: {folder}")
                    shutil.rmtree(folder)  
            
        else:
            print(f"tmp folder does not exist ({base_name})")
        
        self.rewrite_contract_clauses(working_directory)
        
        result = True
        return result
                       
    def start_synth(self,
                fuzzer,
                catcher: bool = False,
                generate_tc: bool = False,
                contract_minimizer: bool = False) -> bool:
        start_time = self.start_time
        logger = FuzzLogger()
        fuzzer.log.start_time = start_time
        logger.start(self.num_test_cases, start_time)
        
        if MALCOS_CONF.executor == 'contract_executor':
            self.initialize_modules(fuzzer)
        
        else:
            fuzzer.model = Factory.get_model(fuzzer.executor.read_base_addresses())
            fuzzer.arch_model = fuzzer.model
        
        Path(fuzzer._work_dir).mkdir(exist_ok=True)
        
        if generate_tc:
            print("[+] Generating test cases")
            for i in range(self.num_test_cases):
                print('.')
                logger.start_round(i)
                # Terminate the fuzzer if the timeout has expired
                if self.timeout:
                    now = datetime.today()
                    if (now - start_time).total_seconds() > self.timeout:
                        logger.timeout()
                        break

                # Generate a test case
                test_case = fuzzer.generator.create_test_case(fuzzer._work_dir + '/generated.asm')
    
                # Prepare inputs
                inputs: List[InputData]
                inputs = fuzzer.input_gen.generate(self.num_inputs, n_actors=test_case.n_actors())

                file = f'{fuzzer._work_dir}/tc{i}'
                Path(file).mkdir(exist_ok=True)

                test_case.save(f'{fuzzer._work_dir}/tc{i}/program.asm')
                
                for j, input_ in enumerate(inputs):
                    if os.path.isdir(file):
                        input_.save(f"{file}/input{j}.bin")
                    else:
                        os.system(f'mkdir -p {file}')
                        input_.save(f"{file}/input{j}.bin")

            os.system(f'rm -r -f {fuzzer._work_dir}/generated.*')
            
        else:
            if catcher:
                metric_avg = initial_metrics = {i: {'precision': 0, 'soundness': 0} for i in range(len(fuzzer.model.contract))}

            violations_sum = 0
            for i in range(self.num_test_cases):
                if not fuzzer._existing_test_case:
                    print(f"\n\n[+] Running program {MALCOS_CONF.program_generator_seed + i}")
                logger.start_round(i)

                if not catcher:
                    if self.timeout:
                        now = datetime.today()
                        if (now - start_time).total_seconds() > self.timeout:
                            logger.timeout()
                            break

                # Generate a test case
                if fuzzer._existing_test_case:
                    test_case = fuzzer.asm_parser.parse_file(fuzzer._existing_test_case, fuzzer.generator, fuzzer.elf_parser)
                    test_case = SynthTestCase.from_test_case(test_case)
                    data_main_bin_file = test_case._asm_path[:-16] + "_small.o"
                    test_case = self.map_addresses(test_case, test_case._asm_path[:-16] + ".o", data_main_bin_file)
                else:
                    test_case = fuzzer.generator.create_test_case(fuzzer._work_dir + '/generated.asm')
                    test_case = SynthTestCase.from_test_case(test_case)
                    data_main_bin_file = test_case._asm_path.replace("generated.asm", "small_generated.o")
                    test_case = self.map_addresses(test_case, test_case._asm_path.replace(".asm", ".o"), data_main_bin_file)
                    
                # Prepare inputs
                inputs: List[InputData]
                if catcher:
                    if fuzzer._input_paths:
                        # Contract minimizer: all the inputs of the round that found the violation
                        inputs = fuzzer.input_gen.load(fuzzer._input_paths)
                    else:
                        inputs = fuzzer.input_gen.generate(self.num_inputs, n_actors=test_case.n_actors())
                else:
                    inputs = self._get_program_inputs(fuzzer, test_case)
                
                # Check if the test case is useful
                if fuzzer._filter(test_case, inputs):
                    continue
                
                
                if catcher:
                    # Catch the traces only
                    self.do_contract_minimizer = contract_minimizer
                    # Contract minimizer (stored inputs given): the inputs are traced as they are, no boosting
                    metric_avg, violation, trace_comparison_dict = self.catcher_round(
                        fuzzer, test_case, inputs, [], self.metric, boost=not fuzzer._input_paths)
                    if violation:
                        violations_sum += 1
                
                else:
                    # Normal test case fuzzing (with the boosted inputs pinned for this program)
                    fuzzer.pinned_boosts = self._program_inputs.boosted
                    try:
                        violation = fuzzer.fuzzing_round(test_case, inputs, [])
                    finally:
                        fuzzer.pinned_boosts = None
                    
                    if not contract_minimizer:
                        if violation: 
                            if self.update_tc:
                                self.num_test_cases = self.num_test_cases - (i+1)
                                self.update_tc = False
                                
                            # 1. Minimize program and inputs with revizor's options
                            enabled_passes = MALCOS_CONF.enabled_passes
                            postprocessor = ContractPostprocessor(fuzzer, fuzzer._isa_spec, self.exe_time)
                            
                            timestamp = datetime.today().strftime('%y%m%d-%H%M%S')
                            runs = postprocessor.prepare_violation(self, timestamp, inputs, test_case, violation)
                            
                            if runs == None:
                                print(f"[+] Not able to capture the arch. state")
                                continue
                            if len(runs) < 2:
                                print(f"[+] Not able to capture the arch. state")
                                continue
                            
                            if not self.nonstop:
                                return runs, timestamp, i+1, False
                        else:
                            if self.reset_cand:
                                if (fuzzer.generator._state - self.org_prog_gen_seed) >= MALCOS_CONF.reset_cand_limit:
                                    timestamp = datetime.today().strftime('%y%m%d-%H%M%S')
                                    MALCOS_CONF.program_generator_seed = fuzzer.generator._state
                                    return None, timestamp, i+1, True  
                            self.update_tc = True  
                    else:
                        if violation:
                            violations_sum += 1
                        else:
                            violations_sum = None
        
        if catcher:
            return metric_avg, violations_sum, trace_comparison_dict
        
        if contract_minimizer:
            return violations_sum
        
        return None
        
    def _get_program_inputs(self, fuzzer, test_case: TestCaseProgram) -> List[InputData]:
        """ Return the inputs of the given program: the stored ones if the program is being re-run,
        otherwise generate new ones (with a new seed) and drop the ones of the previous program """
        program_seed = test_case.generator_seed
        if self._program_inputs is not None and self._program_inputs.program_seed == program_seed:
            return self._program_inputs.inputs

        # Every program gets its own input seed, derived from the program seed (or random if the
        # input seed is not fixed), so that the inputs do not depend on the fuzzer instance
        if MALCOS_CONF.input_gen_seed:
            fuzzer.input_gen._state = random.Random(
                f"{MALCOS_CONF.input_gen_seed}:{program_seed}").randint(1, pow(2, 32) - 1)
        else:
            fuzzer.input_gen._state = 0  # the generator will pick a random seed

        inputs = fuzzer.input_gen.generate(self.num_inputs, n_actors=test_case.n_actors())
        self._program_inputs = _ProgramInputs(program_seed, inputs)
        return inputs

    """
    methods to obtain architectural information for synthesis
    """ 
    def map_addresses(self, test_case: TestCaseProgram, bin_file: str, data_main_bin_file: str) -> None:
        dump = run(
            f"objcopy --only-section=.data.main -O binary {bin_file} {data_main_bin_file}",
            shell=True,
            check=True,
            capture_output=True)
        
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
    
    def print_contract(self):
        print("{")
        for expr in MALCOS_CONF.contract_cand:
            print("\t" + str(expr))
        print('}')
        
    """
    refiner_call: Refine the contract using the refiner
    """ 
    def refiner_call(self, runs, timestamp, index, count_fails, prog_gen_seed, count_fails_limit, input_gen_seed, working_directory):
        import re
        import subprocess
        import signal
        import os
        
        # ------------------------------------------- #
        # Constraints generation
        # ------------------------------------------- #
        
        # Synthesis files:
        theory_fname = "theory-" + timestamp + ".rkt"
        expr_fname = "expr-" + timestamp + ".txt"
        expr_path = os.path.join(working_directory, expr_fname)
        theory_path = os.path.join(working_directory, theory_fname)
        
        cleaner = Cleaner(MALCOS_CONF.contract_cand)
        refiner = Refiner(theory_fname, working_directory, MALCOS_CONF.synth_depth)
        
        reference_length = len(next(iter(runs.values())).archstates)
        runs = {key: run for key, run in runs.items() if len(run.archstates) == reference_length}

        # Apply refinement and constraint generation
        for run in runs.values():
            refiner.map(run)
        refiner.generate_constraints(None, runs, self.counter_examples)
        
        # ------------------------------------------- #
        # Clauses Refinement
        # ------------------------------------------- #
        print(f"\n[INFO] Refining expressions...")
        all_unsat = True  # Track if all states return "unsat"

        # One Racket process per state (each with its own copy of the theory file), all running
        # in parallel and sharing a single deadline of MALCOS_CONF.refine_timeout seconds
        import time
        with open(theory_path, "r") as file:
            content = file.read()
        # No query for the final state (pc is None): it has no instruction, so its clause would get
        # no instruction condition, and it is the most expensive query. Its registers stay in the
        # theory file, as the post-state of the last instruction.
        pending = [state_idx for state_idx, xstate in enumerate(runs[0].archstates) if xstate.pc is not None]
        # Only the instructions where the target distinguishes the counterexample: the other ones
        # (e.g., those computing the operands of the leaking instruction) also see different values
        # in the two runs, but a clause on them does not describe the target
        if self.divergence_states is not None:
            pending = [state_idx for state_idx in pending if state_idx in self.divergence_states]
            print(f"[INFO] Synthesizing only at the divergence states: {pending}")
        max_procs = max(1, min(len(pending), MALCOS_CONF.refine_max_procs or os.cpu_count() or 1))
        deadline = time.monotonic() + MALCOS_CONF.refine_timeout
        running = {}    # state_idx -> (process, theory path, output path)
        outputs = {}    # state_idx -> Racket output
        timed_out = []  # states killed (or never started) when the deadline expired

        while pending or running:
            while pending and len(running) < max_procs:
                state_idx = pending.pop(0)
                state_theory_path = theory_path[:-len(".rkt")] + f"-{state_idx}.rkt"
                with open(state_theory_path, "w") as file:
                    # Replace the first occurrence of "(optimize-for-idx X)"
                    file.write(re.sub(r"\(optimize-for-idx \d+\)", f"(optimize-for-idx {state_idx})", content, count=1))
                # stdout goes to a file: a full pipe would block a process while others are polled
                state_out_path = state_theory_path[:-len(".rkt")] + ".out"
                with open(state_out_path, "w") as out_file:
                    process = subprocess.Popen(["racket", state_theory_path], stdout=out_file, start_new_session=True)
                running[state_idx] = (process, state_theory_path, state_out_path)

            for state_idx, (process, state_theory_path, state_out_path) in list(running.items()):
                if process.poll() is not None:
                    with open(state_out_path, "r") as file:
                        outputs[state_idx] = file.read()
                    os.remove(state_theory_path)
                    os.remove(state_out_path)
                    del running[state_idx]

            if time.monotonic() > deadline:
                for state_idx, (process, state_theory_path, state_out_path) in running.items():
                    try:
                        os.killpg(process.pid, signal.SIGKILL)  # also kills the solver (z3) child
                    except ProcessLookupError:
                        pass  # finished right after the last poll
                    process.wait()
                    os.remove(state_theory_path)
                    os.remove(state_out_path)
                timed_out = sorted(list(running) + pending)
                running, pending = {}, []
            elif running:
                time.sleep(0.5)

        # Write the outputs in state order, as the sequential version did
        with open(expr_path, "a") as file:
            for state_idx in sorted(outputs):
                file.write(outputs[state_idx])
                if "Unsat" not in outputs[state_idx]:
                    all_unsat = False  # Found at least one non-unsat state

        if not all_unsat:
            ############################
            # temporal patch (Improved):
            def to_hex_format(match):
                # match.group(1) is the decimal string
                val = int(match.group(1))
                hex_val = f"{val:016x}" # Converts to hex and pads to 16 chars
                return f'(BS (bv #x{hex_val} 64))'

            # Regex pattern looks for (BS (bv [digits] 64))
            # where [digits] does NOT start with #x
            pattern = r'\(BS \(bv (\d+) 64\)\)'
            try:
                with open(expr_path, 'r') as file:
                    content = file.read()

                new_content = re.sub(pattern, to_hex_format, content)

                with open(expr_path, 'w') as file:
                    file.write(new_content)
            except Exception as e:
                print(f"Error when processing: {e}")
            # end of temporal patch:
            ############################

        for state_idx in timed_out:
            print(f"[-] Hit timeout for Racket process on state {state_idx}")
            count_fails += 1
            if count_fails > count_fails_limit:
                return prog_gen_seed, False, count_fails, input_gen_seed

        if all_unsat:
            count_fails += 1
            violation_dir = f"{working_directory}/cex"
            if os.path.isdir(f"{violation_dir}/violation-{timestamp}"):
                shutil.rmtree(f"{violation_dir}/violation-{timestamp}")
            os.remove(theory_path)
            os.remove(expr_path)
            return prog_gen_seed, False, count_fails, input_gen_seed

        # Process the expr file for simplified expressions
        with open(expr_path, "r") as file:
            lines = file.readlines()
            s = "\n".join(lines[1:]).replace("\n", "")
            # s = "\n".join(lines).replace("\n", "") # ConjunCT patch
            pattern = r'\(IF\s+\(.+?\)\s+\(.+?\)\)\s*instruction\s+idx:\s*\d+'
            matches = re.findall(pattern, s, re.DOTALL)
            simplified_s_list = []
            for match in matches:
                parts = match.split('instruction idx: ')
                s = parts[0][:-1]
                idx = parts[1].strip()
                if self.generalize:
                    simplified_s = cleaner.simplify_expression(s, idx, working_directory, refiner, self.generalize, timestamp, expr_fname)
                    simplified_s_list.append(simplified_s)

                    # Append simplified expressions to expr file
                    with open(working_directory + "/" + "cleaner" + timestamp + ".txt", "a") as file:
                        file.write('\nidx:' + idx + '\tsimplified:' + simplified_s + '\n')
                else:
                    simplified_s_list.append(s)
                    # Append simplified expressions to expr file
                    with open(working_directory + "/" + "cleaner" + timestamp + ".txt", "a") as file:
                        file.write('\nidx:' + idx + '\tsimplified:' + s + '\n')

        
        os.remove(os.path.join(working_directory, expr_fname))
        
        # update candidate 
        for expr in simplified_s_list:
            MALCOS_CONF.contract_cand.append(expr)
        
        print("[+] Current contract:")
        self.print_contract()
        
        return prog_gen_seed, True, count_fails, input_gen_seed
    
    """
    methods for the Contract minimizer: aim to minimize the already unified contract
    1. move_counterexamples: move counterexamples to a separate directory (necessary due to resetting)
    2. Minimize the contract
    3. Check with the threasold if we can minimize more maintaining the same coverage
    """ 
    def contract_minimizer_call(self, instruction_set, timestamp, working_directory):
        self.start_time = datetime.today()
        contract_minimizer = ContractMinimizer(self, f"{working_directory}/all-cex", f"{working_directory}/cex", instruction_set, timestamp)
        
        # 1. Move all counterexamples to a separate directory
        contract_minimizer.move_counterexamples()

        # 2. Minimize the contract: rerun the saved rounds and select the clauses that keep every
        # pair of inputs the target distinguishes with the fewest over-leaked pairs
        with self.exe_time.Timer('Minimization: Select Clauses', self.exe_time):
            MALCOS_CONF.contract_cand = contract_minimizer.minimize(contract_minimizer.final_directory, instruction_set)

        # All the candidate clauses, the least over-leaking first
        log_out = working_directory + "/" + "final-sorted-contract" + ".out"
        with open(log_out, 'a') as f:
            f.write(f"Ordered contract at {timestamp}:\n")
            for cl_expr in contract_minimizer.ranked_clauses:
                f.write(f'"{cl_expr}"\n')

        log_out = working_directory + "/" + "final-minimized-contract" + ".out"
        with open(log_out, 'a') as f:
            f.write(f"Ordered contract at {timestamp}:\n")
            for cl in MALCOS_CONF.contract_cand:
                f.write(f'"{cl}"\n')     
        
        return MALCOS_CONF.contract_cand
                
  
    """
    catcher round: collect contract and hardware traces for the given test
    case and inputs without checking for the violation
    """ 
    def catcher_round(self, fuzzer, test_case: TestCaseProgram, inputs: List[InputData],
                      starting_ignore_list: List[int], metric, boost: bool = True) -> Optional[Violation]:

        # If a list of ignored inputs is provided, set it in the executor
        if starting_ignore_list:
            fuzzer.executor.set_ignore_list(starting_ignore_list)

        # Initialize the round manager and load the test case
        round_manager = _RoundManager(fuzzer, test_case, inputs)

        if not boost:
            # Contract minimizer: trace exactly the given inputs (no boosting) and leave the
            # comparison to the caller, which reads self.ctraces and self.htraces
            self.ctraces = fuzzer.model.trace_test_case(inputs, round_manager.conf.model_nesting)
            self.htraces = fuzzer.executor.trace_test_case(inputs, round_manager.conf.executor_n_reps)
            return {}, 0, {}

        round_manager._boost_inputs()

        candidate_traces = round_manager.fuzzer.model.trace_test_case(round_manager.boosted_inputs,
                                                                      round_manager.conf.model_nesting)

        self.ctraces = round_manager.ctraces = candidate_traces
        
        target_traces = round_manager.fuzzer.executor.trace_test_case(round_manager.boosted_inputs,
                                            round_manager.conf.executor_n_reps)
        
        self.htraces = round_manager.htraces = target_traces
            
        trace_comparison_dict = self._get_traces()
        
        round_manager._check_violations()
             
        if metric != 'None':
            if not self.do_contract_minimizer: 
                metrics_dict = {}      
                for idx, metrics in trace_comparison_dict.items():
                    d = metrics['Distinguishable']
                    cd = metrics['Candidate_distinguishable']
                    td = metrics['Target_distinguishable']

                    precision = 0 if (d == 0 and cd == 0) else round(d / (cd + d), 2)
                    soundness = 0 if (d == 0 and td == 0) else round(d / (td + d), 2)

                    metrics_dict[idx] = {
                        'precision': precision,
                        'soundness': soundness,
                        'violation': True if d != 0 else False
                    }
            else:
                d = trace_comparison_dict['Distinguishable']
                cd = trace_comparison_dict['Candidate_distinguishable']
                td = trace_comparison_dict['Target_distinguishable']
                
                precision = 0 if (d == 0 and cd == 0) else round(d / (cd + d), 2)
                soundness = 0 if (d == 0 and td == 0) else round(d / (td + d), 2)

                metrics_dict = {
                    'precision': precision,
                    'soundness': soundness,
                    'violation': True if d != 0 else False
                }
                    
            return metrics_dict, 0, trace_comparison_dict
        
        else:
            self.do_contract_minimizer = True
            trace_comparison_dict = self._get_traces()
            self.do_contract_minimizer = False
            return 0, 0, trace_comparison_dict
    
    
    def _get_traces(self) -> None:
        """ Check the collected traces for contract violations """
        assert self.ctraces and len(self.ctraces) == len(self.htraces), \
            f"Invalid number of c- or htraces: {len(self.ctraces)} vs {len(self.htraces)}"
        
        trace_comparison_dict = {}
        
        if not self.do_contract_minimizer:
            cetraces_list = [ctrace._etraces for ctrace in self.ctraces]
            expr_columns = list(zip(*cetraces_list))
            for index, column in enumerate(expr_columns):
                expr_trace_comparison_dict = self.check_distinguishable_inputs(self.htraces, column)
                trace_comparison_dict[index] = expr_trace_comparison_dict
        
        else:
            trace_comparison_dict = self.check_distinguishable_inputs(self.htraces, self.ctraces)

        return trace_comparison_dict
        
    def check_distinguishable_inputs(self, target_traces, candidate_traces):
        candidate_comparison = {}
        target_comparison = {}
        final_comparison = {'No_distinguishable': 0, 'Distinguishable': 0, 
                            'Candidate_distinguishable': 0, 'Target_distinguishable': 0}
        
        # 1. Compare traces between inputs
        for i, (candidate_value, target_value) in enumerate(zip(candidate_traces, target_traces)):
            # Initialize an empty list to store comparison results for the current index
            candidate_comparison[i] = []
            target_comparison[i] = []

            # Compare the current values in both lists
            for candidate_trace in candidate_traces:
                candidate_comparison[i].append(candidate_value._hash == candidate_trace._hash)

            for target_trace in target_traces:
                target_comparison[i].append(target_value._hash == target_trace._hash)

        # 2. Compare traces between contracts
        for key in candidate_comparison:
            # Compare the values at the same index in both lists
            for i in range(min(len(candidate_comparison[key]), len(target_comparison[key]))):
                if candidate_comparison[key][i] == True and target_comparison[key][i] == True:
                    final_comparison['No_distinguishable'] += 1
                elif candidate_comparison[key][i] == False and target_comparison[key][i] == False:
                    final_comparison['Distinguishable'] += 1
                elif candidate_comparison[key][i] == False and target_comparison[key][i] == True:
                    final_comparison['Candidate_distinguishable'] += 1
                elif candidate_comparison[key][i] == True and target_comparison[key][i] == False:
                    final_comparison['Target_distinguishable'] += 1

        return final_comparison
    
    """
    validation round: collect trace comparison to calculate metrics
    reproduce_validation_set: reproduce the validation set and collect traces to calculate metrics
    precision_and_soundness: calculates the metrics and returns the dataframe
    """  
    def reproduce_validation_set(self, args):
        self.start_time = datetime.today()
        self.do_contract_minimizer = True
        num_test_cases = 10000 #validation
        MALCOS_CONF.program_generator_seed = 1
        # MALCOS_CONF.program_generator_seed = 10
        
        ## program-level:
        # num_test_cases = 1 #validation
        
        trace_comparison = {}
        
        # Normal reproduce mode
        for i in range(num_test_cases):
            tc = f"tc{i}"
            if tc not in trace_comparison:
                trace_comparison[tc] = {}
            print(f"Validating contracts {os.path.basename(self.config)} [{i}/{num_test_cases}]")
            self.num_test_cases = 1
            fuzzer = Factory.get_fuzzer(args.instruction_set,
                            args.working_directory, self.testcase, "")
            _, _, trace_comparison[tc] = self.start_synth(fuzzer, True, False, self.do_contract_minimizer)
            MALCOS_CONF.program_generator_seed +=1
        
        return trace_comparison

        
    def precision_and_soundness(self, args, trace_comparison, df):
        new_df = pd.DataFrame(columns=['No_distinguishable', 'Distinguishable',
                            'Target_distinguishable', 'Candidate_distinguishable',])
        for key in trace_comparison:
            tc_data = {
                'No_distinguishable': trace_comparison[key]['No_distinguishable'], 
                'Distinguishable': trace_comparison[key]['Distinguishable'],
                'Target_distinguishable': trace_comparison[key]['Target_distinguishable'], 
                'Candidate_distinguishable': trace_comparison[key]['Candidate_distinguishable'],
            }

            new_df.loc[len(new_df)] = tc_data

        aux_df = new_df.sum() 
        
        #using [new] formula
        specificity = 'NaN' if (aux_df['No_distinguishable'] == 0 and aux_df['Candidate_distinguishable'] == 0) else aux_df['No_distinguishable'] / (aux_df['Candidate_distinguishable'] + aux_df['No_distinguishable'])
        if specificity != 'NaN':
            specificity = round(specificity, 2)
        soundness = 'NaN' if (aux_df['Distinguishable'] == 0 and aux_df['Target_distinguishable'] == 0) else aux_df['Distinguishable'] / (aux_df['Target_distinguishable'] + aux_df['Distinguishable'])
        if soundness != 'NaN':
            soundness = round(soundness, 2)
        precision = 'NaN' if (aux_df['Distinguishable'] == 0 and aux_df['Candidate_distinguishable'] == 0) else aux_df['Distinguishable'] / (aux_df['Candidate_distinguishable'] + aux_df['Distinguishable'])
        if precision != 'NaN':
            precision = round(precision, 2)
        negative_precision = 'NaN' if (aux_df['No_distinguishable'] == 0 and aux_df['Target_distinguishable'] == 0) else aux_df['No_distinguishable'] / (aux_df['Target_distinguishable'] + aux_df['No_distinguishable'])
        if negative_precision != 'NaN':
            negative_precision = round(negative_precision, 2)

        data ={
            'Target': MALCOS_CONF.contract_target,
            'Candidate':MALCOS_CONF.contract_cand, 
            'No_distinguishable': aux_df['No_distinguishable'], 
            'Distinguishable': aux_df['Distinguishable'],
            'Target_distinguishable': aux_df['Target_distinguishable'], 
            'Candidate_distinguishable': aux_df['Candidate_distinguishable'],
            'precision': precision,  
            'specificity': specificity,
            'soundness': soundness,
            'negative_precision': negative_precision,
            'Depth': MALCOS_CONF.synth_depth, 
            'Npex': MALCOS_CONF.positive_examples, 
            'Contract-Minimizer': args.contract_minimizer
        }
            
        df.loc[len(df)] = data

        return df
        