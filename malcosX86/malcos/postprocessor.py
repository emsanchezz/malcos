from typing import List, Dict, Type, Any, Tuple, Optional
import os, glob, json
from pathlib import Path
import shutil
from datetime import datetime
from copy import deepcopy
from math import log2
import random
from itertools import combinations

from .revizor.postprocessing.minimizer import Minimizer, PassDesc
from typing import List, Dict, Type
from .revizor.isa_spec import InstructionSet
from .revizor.postprocessing.instruction_passes import BaseInstructionMinimizationPass, InstructionRemovalPass, \
    InstructionSimplificationPass, NopReplacementPass, ConstantSimplificationPass, \
    MaskSimplificationPass, LabelRemovalPass, FenceInsertionPass
from .revizor.postprocessing.input_passes import BaseInputMinimizationPass, InputSequenceMinimizationPass, \
    DifferentialInputMinimizerPass
from .revizor.postprocessing.analysis_passes import AddViolationCommentsPass
from .revizor.postprocessing.progress_printer import ProgressPrinter
from .revizor.factory import get_minimizer
from .revizor.stats import FuzzingStats
from .revizor.tc_components.actor import ActorMode
from .revizor.logs import warning, error
from .revizor.tc_components.test_case_data import InputData, InputTaint
from .revizor.traces import CTrace, TraceBundle, ContractEqClass, HardwareEqClass
from .revizor.config import CONF

STAT = FuzzingStats()

from .config import MALCOS_CONF
from .analyser import is_ignored_measurement
from .interfaces import SynthTestCase, Run

TMP_DIR = "/tmp/rvzr_minimize"

# Isolated RNG for PEX reproducibility: the program generator re-seeds the global
# `random` module for every program, so a global seed would be overwritten.
RANDOM_SEED = 29
_PEX_RNG = random.Random(RANDOM_SEED)

_PEX_INPUTS_PER_CLASS: int = 50
""" Inputs (the seed + random variants) generated per minimized CEX input when searching for PEX """


class CopyDifferentialInputMinimizerPass(DifferentialInputMinimizerPass):
    """
    Variant of Revizor's differential input minimization (MALCOS_CONF.input_diff_mode == "copy")
    that only copies values from the first violating input into the second one, never zeroes them.
    The two inputs end up differing only where the violation needs it, and every value is still
    one of the original run: zeroing creates values that did not occur (e.g., several registers
    equal to 0) that the synthesis can use as accidental explanations, and 0 is a special value
    for many contracts. As in the original pass, blocks of decreasing size are tried.
    """
    name = "Differential Input Minimizer (copy)"

    def run(self, test_case, _, org_violation):
        inputs = org_violation.input_sequence

        # Disable boosting for this pass as we already operate on the boosted inputs
        org_ipc = CONF.inputs_per_class
        CONF.inputs_per_class = 1

        # The two violating inputs; the rest are ignored (locally, to avoid side effects)
        violating_input_ids = [m.input_id for m in org_violation.measurements][:2]
        local_ignore_list = [i for i in range(len(inputs)) if i not in violating_input_ids]
        input_a = inputs[violating_input_ids[0]]
        input_b = inputs[violating_input_ids[1]]
        input_b_org = deepcopy(input_b)

        self._progress.pass_msg("Copying values between inputs"
                                f" {violating_input_ids[0]} and {violating_input_ids[1]}")
        leaked = []
        for actor_id in range(len(CONF.get_actors_conf())):
            region_offset = 0
            for region_name in ['main', 'faulty', 'gpr', 'simd']:
                a = input_a[actor_id][region_name]
                b = input_b[actor_id][region_name]
                b_org = input_b_org[actor_id][region_name]
                region_size = len(a)
                i = 0
                while i < region_size:
                    if a[i] == b[i]:
                        i += 1
                        continue
                    # Largest aligned power-of-2 block (at most 64 entries) not crossing the region
                    block_size = 2 ** int(log2(min(64 - (i % 64), region_size - i)))
                    while block_size > 1 and i % block_size != 0:
                        block_size //= 2
                    # Copy the block from a into b; halve it while the violation disappears
                    while True:
                        b[i:i + block_size] = a[i:i + block_size]
                        if self._check_for_violation(test_case, inputs, local_ignore_list):
                            i += block_size
                            break
                        b[i:i + block_size] = b_org[i:i + block_size]
                        if block_size == 1:
                            leaked.append(actor_id * 0x4000 + region_offset + i * 8)
                            i += 1
                            break
                        block_size //= 2
                region_offset += region_size * 8

        self._progress.pass_msg(f"Result: Leaked {len(leaked)} bytes")
        self._progress.pass_msg(f"Addresses: {[hex(x) for x in leaked]}")

        CONF.inputs_per_class = org_ipc
        return inputs

class ContractPostprocessor(Minimizer):
    """
    Main class for the postprocessing module. It selects the appropriate minimization passes
    based on the command-line arguments, and then runs them.
    """

    ignore_list: List[int]
    """ List of input IDs that will be ignored during minimization """

    pass_map: Dict[str, PassDesc]
    """ Mapping of pass names to their classes """

    _instruction_passes: List[Type[BaseInstructionMinimizationPass]]
    _input_passes: List[Type[BaseInputMinimizationPass]]
    _analysis_passes: List[Type[BaseInstructionMinimizationPass]]
    
    def __init__(self, fuzzer, instruction_set_spec: InstructionSet, exe_time):
        self.minimizer = get_minimizer(fuzzer, instruction_set_spec)
        if MALCOS_CONF.input_diff_mode == "copy":
            self.minimizer.pass_map["input_diff_pass"] = PassDesc(CopyDifferentialInputMinimizerPass, False)
        self.exe_time = exe_time
        
        if "info" in MALCOS_CONF.logging_modes:
            MALCOS_CONF.logging_modes.remove("info")

        os.makedirs(os.path.join(TMP_DIR, fuzzer._work_dir.split('/')[-1]), exist_ok=True)
        
    def prepare_violation(self, synthesizer, timestamp, inputs, test_case, violation):
        try: 
            runs = Run()
        
            # subdirectory for the violation 
            violation_dir = f"{self.minimizer._fuzzer._work_dir}/cex"
            self._store_violation_artifact(violation, violation_dir, timestamp)
        
            """
            Run minimization passes 
            """                
            # 1. get counterexamples
            print(f"[DEBUG] Getting counterexamples")
            # with self.exe_time.Timer('Counter-Examples', self.exe_time):
            cex = self.get_counterexamples(synthesizer, violation, timestamp, test_case)
                
            if not cex:
                print("Program non-reproducible during input minimization. Reverting")
                if os.path.isdir(f"{violation_dir}/violation-{timestamp}"):
                    shutil.rmtree(f"{violation_dir}/violation-{timestamp}")
                return None
            
            # Keep all the inputs of the round (stored by _store_violation_artifact) for the contract
            # minimizer, and record which of them are the counterexample pair
            self._store_cex_ids(violation, timestamp, violation_dir)

            # 2. Minimize program and data with the already taken counter-examples
            if synthesizer.minimize:
                inputs = list(cex[0])
                minimized_dir = f"{violation_dir}/violation-{timestamp}"
                os.makedirs(minimized_dir, exist_ok=True)
                with self.exe_time.Timer('Program/Data Minimization', self.exe_time):
                    test_case_, inputs_, violation_ = self.run(
                        synthesizer=synthesizer,
                        test_case_asm=f"{violation_dir}/violation-{timestamp}/program.asm",
                        inputs=inputs,
                        test_case_outfile=f"{minimized_dir}/minimized/program.asm",
                        input_outdir=f"{minimized_dir}/minimized/inputs",
                        n_attempts=1, # make it a parameter
                        enable_instruction_pass=True,
                        enable_simplification_pass=False, # not for now (?)
                        enable_nop_pass=False, # not for now (?)
                        enable_constant_pass=False, # not for now (?) can be problematic with op_value == 0 cases?
                        enable_mask_pass=False, # not for now (?)
                        enable_label_pass=False, # not for now (?)
                        enable_fence_pass=False, # not for now (?)
                        enable_input_seq_pass=True,
                        enable_input_diff_pass=True, # minimizes differences between inputs
                        enable_source_analysis=True, # speculation source identification pass
                        enable_comment_pass=False, # adds comments to the assembly file with details about the violation.
                    )
                
                if test_case_:
                    test_case = test_case_
                    violation = violation_
                    inputs = inputs_
                
                else:
                    if os.path.isdir(f"{violation_dir}/violation-{timestamp}"):
                        shutil.rmtree(f"{violation_dir}/violation-{timestamp}")
                    return None
            
            # inputs id might have changed, better to take them again            
            # with self.exe_time.Timer('Counter-Examples', self.exe_time):
            cex = self.get_counterexamples(synthesizer, violation, timestamp, test_case)
                
            if not cex:
                print("Program non-reproducible during input minimization. Reverting")
                if os.path.isdir(f"{violation_dir}/violation-{timestamp}"):
                    shutil.rmtree(f"{violation_dir}/violation-{timestamp}")
                return None

            # 3. instructions where the target distinguishes the cex: only those are synthesized
            synthesizer.divergence_states = self.get_divergence_states(cex[0])
            print(f"[DEBUG] Target divergence states: {synthesizer.divergence_states}")

            # 4. get positive examples on the minimized program, starting from the minimized cex
            pex = []
            if isinstance(synthesizer.positive_examples, int) and synthesizer.positive_examples > 0:
                print(f"[DEBUG] Getting positive examples")
                with self.exe_time.Timer('Positive Examples', self.exe_time):
                    pex = self.get_positiveexamples(test_case, cex[0], violation.ctrace,
                                                    synthesizer.positive_examples,
                                                    synthesizer.divergence_states)

            # 5. merge cex and pex (cex MUST come first: the refiner distinguishes them by position)
            run_inputs = cex + pex

            # 6. capture arch. information
            with self.exe_time.Timer('Capture States', self.exe_time):
                runs = self.capture(test_case, run_inputs)

            return runs

        finally:
            self.cleanup_temp_files()
    
    def cleanup_temp_files(self):
        """Limpia los archivos temporales de forma agresiva."""
        temp_dir = os.path.join(TMP_DIR, self.minimizer._fuzzer._work_dir.split('/')[-1])
        
        if os.path.exists(temp_dir):
            try:
                shutil.rmtree(temp_dir)
                os.makedirs(temp_dir, exist_ok=True)
            except Exception as e:
                print(f"Error while cleaning up temp files: {e}")
        
    def capture(self, test_case, inputs):
        runs = {}
        
        self.minimizer._fuzzer.model.load_test_case(test_case)
        self.minimizer._fuzzer.executor.load_test_case(test_case)
        self.minimizer._fuzzer.model.traceable = True
        
        id = 0
        for input_tuple in inputs:
            input_0, input_1 = input_tuple
        
            run_0 = self.minimizer._fuzzer.model.execute(input_0) 
            run_0.id = id
            run_0.inputs.append(input_0)
            runs[id] = run_0

            id += 1

            run_1 = self.minimizer._fuzzer.model.execute(input_1)
            run_1.id = id
            run_1.inputs.append(input_1)
            runs[id] = run_1

            id += 1

        # for run in runs.values():
        #     for archstate in run.archstates:
        #         if archstate.pc is None:
        #             archstate.regs = [0 if i != 7 else archstate.regs[i] for i in range(len(archstate.regs))]

        return runs
    
    def get_positiveexamples(self, test_case, cex_pair: Tuple[InputData, InputData],
                             target_ctrace: CTrace, size: int,
                             divergence_states: Optional[List[int]]) -> List[Tuple[InputData, InputData]]:
        """
        Select pairs of inputs that neither the candidate nor the target distinguishes on the
        minimized program (same contract trace AND same target/hardware trace): the synthesized
        clause must not distinguish them either.

        The candidates are the two minimized CEX inputs plus fully random variants of them (not
        boosted with the taints of the candidate: once the candidate has a clause depending on most
        of the input, the boosted variants are copies of the seeds and constrain nothing).

        A pair is usable if both inputs follow the control flow of the CEX (the refiner compares the
        states position by position) and their architectural states differ at the divergence
        states (the instructions being synthesized; all of them if unknown): otherwise any clause
        satisfies it. Selection:
        - Pairs in the candidate class of the violation first; pairs of other candidate classes
          only fill the remaining slots
        - Within each, half of the pairs where the target observes something and half where it
          observes nothing (a kind fills the slots the other cannot)
        - Within each kind, the pairs whose states differ the most first
        :return: up to `size` pairs
        """
        # Per-violation determinism, independent of previous violations
        _PEX_RNG.seed(RANDOM_SEED)
        fuzzer = self.minimizer._fuzzer
        seeds = list(cex_pair)

        # Fully random variants (no input element tainted); the seeds come first
        no_taints = [InputTaint(len(seed)) for seed in seeds]
        inputs = fuzzer.input_gen.generate_boosted(seeds, no_taints, _PEX_INPUTS_PER_CLASS)

        # Candidate traces, control flow and architectural states of every input
        model = fuzzer.model
        model.load_test_case(test_case)
        model.traceable = True
        ctraces = model.trace_test_case(inputs, CONF.model_max_nesting)
        runs = [model.execute(input_) for input_ in inputs]
        flows = [tuple(state.pc for state in run.archstates) for run in runs]
        cex_flow = flows[0]

        # Target / hardware traces, without the ignore list set by the minimizer
        executor = fuzzer.executor
        executor.load_test_case(test_case)
        org_ignore_list = list(getattr(executor, 'ignore_list', []))
        executor.set_ignore_list([])
        try:
            htraces = executor.trace_test_case(inputs, CONF.executor_sample_sizes[-1])
        finally:
            executor.set_ignore_list(org_ignore_list)

        # States compared: the divergence states (and the next one, where their POST values are)
        if divergence_states is None:
            divergence_states = [i for i, state in enumerate(runs[0].archstates) if state.pc is not None]
        compared = sorted({j for i in divergence_states for j in (i, i + 1)
                           if j < len(runs[0].archstates)})

        def as_dict(values):
            # registers are stored as lists (by index), memory values as dicts (by address)
            return values if isinstance(values, dict) else dict(enumerate(values or []))

        def state_difference(a, b):
            """ Number of registers / memory values that differ at the compared states """
            n = 0
            for i in compared:
                state_a, state_b = runs[a].archstates[i], runs[b].archstates[i]
                for values_a, values_b in ((state_a.regs, state_b.regs), (state_a.mems, state_b.mems),
                                           (state_a.post_regs, state_b.post_regs)):
                    values_a, values_b = as_dict(values_a), as_dict(values_b)
                    n += sum(values_a.get(k) != values_b.get(k) for k in set(values_a) | set(values_b))
            return n

        # Groups of inputs with the CEX control flow, the same candidate trace and the same target
        # trace (the target traces are compared with the analyser, as the fuzzer does)
        groups: List[List[int]] = []
        for i in range(len(inputs)):
            if flows[i] != cex_flow or is_ignored_measurement(htraces[i]):
                continue
            for group in groups:
                if ctraces[group[0]] == ctraces[i] and \
                        fuzzer.analyser.htraces_are_equivalent(htraces[group[0]], htraces[i]):
                    group.append(i)
                    break
            else:
                groups.append([i])

        # Usable pairs: (in the violation class, target observes something, difference, tiebreak, pair)
        pairs = []
        for group in groups:
            in_violation_class = ctraces[group[0]] == target_ctrace
            # contract traces hold a None for every clause and instruction where nothing is observed
            observed = any(value is not None for value in htraces[group[0]]._untyped) \
                if isinstance(htraces[group[0]], CTrace) else len(htraces[group[0]]) > 0
            for a, b in combinations(group, 2):
                difference = state_difference(a, b)
                if difference > 0:
                    pairs.append((in_violation_class, observed, difference, _PEX_RNG.random(), (a, b)))

        def select(candidates, n):
            """ Half observed / half not observed, the most different first """
            observed, silent = [sorted((p for p in candidates if p[1] == kind), key=lambda p: (-p[2], p[3]))
                                for kind in (True, False)]
            # Each kind takes its half; the slots that one kind cannot fill go to the other
            n_observed = min(len(observed), max((n + 1) // 2, n - len(silent)))
            n_silent = min(len(silent), n - n_observed)
            return observed[:n_observed] + silent[:n_silent]

        selected = select([p for p in pairs if p[0]], size)
        selected += select([p for p in pairs if not p[0]], size - len(selected))
        pex = [(inputs[a], inputs[b]) for *_, (a, b) in selected]

        n_same_flow = sum(flow == cex_flow for flow in flows)
        n_violation = sum(p[0] for p in selected)
        n_observed = sum(p[1] for p in selected)
        print(f"[DEBUG] PEX candidates: {len(inputs)} inputs, {n_same_flow} with the CEX control flow, "
              f"{len(groups)} classes, {len(pairs)} usable pairs "
              f"({sum(p[0] for p in pairs)} in the violation class)")
        print(f"[DEBUG] Generated {len(pex)}/{size} positive examples on the minimized program: "
              f"{n_violation} in the violation class, {n_observed} where the target observes something, "
              f"{len(pex) - n_observed} where it observes nothing")
        if len(pex) < size:
            print(f"[WARN] Only {len(pex)} usable positive examples")
        return pex

    def get_divergence_states(self, cex_pair: Tuple[InputData, InputData]) -> Optional[List[int]]:
        """
        Indices of the states (instructions) at which the target trace of the CEX pair differs.
        Only available when the target is a contract (ContractExecutor): every entry of its
        per-clause traces is tagged with the traced instruction it belongs to (etrace_states;
        deferred POST entries are appended while tracing the next instruction).
        :return: the sorted indices, or None (synthesize every state) if the target is a CPU
        """
        executor = self.minimizer._fuzzer.executor
        if not hasattr(executor, 'contract_targ'):
            return None

        traces = executor.trace_test_case(list(cex_pair), 1)
        if any(getattr(trace, '_etrace_states', None) is None for trace in traces):
            return None

        def by_state(values, states):
            grouped: Dict[int, list] = {}
            for value, state in zip(values, states):
                grouped.setdefault(state, []).append(value)
            return grouped

        states = set()
        for k, (etrace_0, etrace_1) in enumerate(zip(traces[0]._etraces or [], traces[1]._etraces or [])):
            grouped_0 = by_state(etrace_0._untyped, traces[0]._etrace_states[k])
            grouped_1 = by_state(etrace_1._untyped, traces[1]._etrace_states[k])
            states.update(state for state in set(grouped_0) | set(grouped_1)
                          if grouped_0.get(state) != grouped_1.get(state))

        return sorted(states) if states else None

    def get_counterexamples(self, synthesizer, violation, timestamp, test_case):
        valid_pairs = []

        for i in range(len(violation.measurements) - 1):
            htrace1 = violation.measurements[i].htrace._hash
            ctrace1 = violation.measurements[i].ctrace._hash

            for j in range(i + 1, len(violation.measurements)):
                htrace2 = violation.measurements[j].htrace._hash
                ctrace2 = violation.measurements[j].ctrace._hash

                if htrace1 != htrace2 and ctrace1 == ctrace2:     
                    i1: InputData = violation.measurements[i].input_
                    i2: InputData = violation.measurements[j].input_
                    valid_pairs.append((i1, i2))
        if valid_pairs:
            selected_pair = [valid_pairs[0]]
            return selected_pair
        else:         
            return None #no difference in htraces found
    
    
    def _store_cex_ids(self, violation, timestamp, path: str) -> None:
        """
        Store in violation-<timestamp>/cex.json which inputs of the round (input_<id>.bin) are the
        counterexample pair: the first pair with the same ctrace and a different htrace, i.e., the
        one get_counterexamples() selects. Used by the contract minimizer
        """
        measurements = violation.measurements
        for i in range(len(measurements) - 1):
            for j in range(i + 1, len(measurements)):
                if measurements[i].htrace._hash != measurements[j].htrace._hash and \
                        measurements[i].ctrace._hash == measurements[j].ctrace._hash:
                    with open(f"{path}/violation-{timestamp}/cex.json", "w") as f:
                        json.dump({'cex': [measurements[i].input_id, measurements[j].input_id]}, f)
                    return

    def _modify_violation_inputs(self, inputs, timestamp, path: str) -> None:
        """
        Deletes existing input_*.bin files in the given directory and saves only the violation ones
        """
        # 1. Deleting existing input_*.bin 
        violation_dir = f"{path}/violation-{timestamp}"
        pattern = os.path.join(violation_dir, "input_*.bin")
        for file_path in glob.glob(pattern):
            os.remove(file_path)

        # 2. Saving new input 
        for i, input_ in enumerate(inputs):
            filename = f"input_{i:04}.bin"
            filepath = os.path.join(violation_dir, filename)
            input_.save(filepath)
    
    def _store_violation_artifact(self, violation, path: str, timestamp) -> None:
        """
        Store a violation artifact into the given directory.

        A violation artifact consists of:
        - the test case that caused the violation (program.asm)
        - the inputs that caused the violation (input_*.bin)
        - the original configuration file (org-config.yaml)
        - the configuration file for reproducing violation from artifact (reproduce.yaml)
        - the configuration file for minimization (minimize.yaml)

        :param violation: the violation to be stored
        :param path: the path to the directory where the artifact should be stored;
                    if empty, the artifact is stored in the current directory
        """
        # if the path is empty, store the artifact in the current directory
        if not path:
            path = "."

        # create a subdirectory for the violation artifact
        violation_dir = f"{path}/violation-{timestamp}"
        Path(path).mkdir(exist_ok=True)
        if Path(violation_dir).exists():
            shutil.rmtree(violation_dir)    
        Path(violation_dir).mkdir()

        # store violation
        test_case = violation.test_case_code
        test_case.save(f"{violation_dir}/program.asm")
        for i, input_ in enumerate(violation.input_sequence):
            input_.save(f"{violation_dir}/input_{i:04}.bin")

        # store the original configuration file
        if MALCOS_CONF._config_path:
            shutil.copy2(MALCOS_CONF._config_path, f"{violation_dir}/org-config.yaml")
        else:
            with open(f"{violation_dir}/org-config.yaml", "w") as f:
                f.write("# Original violation used a default config, hence this file is empty\n")

        # create patched configs for reproducing and minimizing the violation
        shutil.copy2(f"{violation_dir}/org-config.yaml", f"{violation_dir}/reproduce.yaml")
        with open(f"{violation_dir}/reproduce.yaml", "a") as f:
            f.write("\n# Overwrite some of the configuration options to reproduce the violation\n")
            f.write(f"input_gen_seed: {violation.input_sequence[0].seed}\n")
            f.write("inputs_per_class: 1\n")
        shutil.copy2(f"{violation_dir}/org-config.yaml", f"{violation_dir}/minimize.yaml")
        with open(f"{violation_dir}/minimize.yaml", "a") as f:
            f.write("\n# Overwrite some of the configuration options to reproduce the violation\n")
            f.write(f"input_gen_seed: {violation.input_sequence[0].seed}\n")

        # we're about to store stats into a file - disable colors
        color_on = MALCOS_CONF.color
        MALCOS_CONF.color = False

        # store the violation report
        with open(f"{violation_dir}/report.txt", "w") as f:
            f.write("# Violation Report\n\n")
            f.write(f"* Test Case ID: {STAT.test_cases - 1}\n")
            f.write(f"* Detected: {datetime.today().strftime('%d.%m.%y at %H:%M:%S')}\n\n")
            f.write("* Time to detection:"
                    f" {(datetime.today() - self.minimizer._fuzzer.log.start_time).total_seconds()}\n")
            f.write("* Statistics:\n")
            f.write(str(STAT) + "\n")

            f.write("\n## Generation Properties\n")
            f.write(f"* Program seed: {test_case.generator_seed}\n")
            f.write(f"* Input seed: {violation.input_sequence[0].seed}\n")
            f.write("* Faulty page properties:\n")
            target_desc = self.minimizer._fuzzer.generator._target_desc
            for actor in test_case.get_actors(sorted_=True):
                actor_id = actor.get_id()
                f.write(f"  - Actor {actor_id}:\n")

                pte_fields = []
                for field in target_desc.pte_bits:
                    offset, default = target_desc.pte_bits[field]
                    value = bool(actor.data_properties & (1 << offset))
                    if value != default:
                        pte_fields.append(f"{field}={value}")
                f.write(f"    * PTE: {'; '.join(pte_fields)}\n")

                if actor.mode != ActorMode.GUEST:
                    continue
                epte_fields = []
                for field in target_desc.epte_bits:
                    offset, default = target_desc.epte_bits[field]
                    value = bool(actor.data_ept_properties & (1 << offset))
                    if value != default:
                        epte_fields.append(f"{field}={value}")
                f.write(f"    * EPTE: {'; '.join(epte_fields)}\n")

        # re-enable colors if enabled previously
        MALCOS_CONF.color = color_on
                     
    def run(self, synthesizer, test_case_asm: str, inputs, test_case_outfile: str, input_outdir: str,
            n_attempts: int, **enabled_passes: Any):
        """ Wrapper of _run that restores the boosting configuration once the minimization is done """
        org_inputs_per_class = MALCOS_CONF.inputs_per_class
        try:
            return self._run(synthesizer, test_case_asm, inputs, test_case_outfile, input_outdir,
                             n_attempts, **enabled_passes)
        finally:
            MALCOS_CONF.inputs_per_class = org_inputs_per_class

    def _run(self, synthesizer, test_case_asm: str, inputs, test_case_outfile: str, input_outdir: str,
             n_attempts: int, **enabled_passes: Any):
        """
        Run the minimization passes based on the command-line arguments, passed as arguments
        to this function. It first reproduces the violation, then run input passes,
        then instruction passes, and finally the analysis passes. The resulting minimized program
        is stored into `test_case_outfile` and the resulting minimized input sequence is stored
        into `input_outdir`.

        :param test_case_asm: Path to the test case assembly file
        :param n_inputs: Number of inputs to use during the minimization
        :param test_case_outfile: Path to store the minimized test case
        :param input_outdir: Path to store the minimized inputs
        :param n_attempts: Number of attempts to run the instruction minimization passes
        :param enabled_passes: Dictionary of arguments to enable/disable the passes.
               Supported keys:
               - enable_instruction_pass
               - enable_simplification_pass
               - enable_nop_pass
               - enable_constant_pass
               - enable_mask_pass
               - enable_label_pass
               - enable_fence_pass
               - enable_input_seq_pass
               - enable_input_diff_pass
               - enable_comment_pass
        :return: None
        """        
        
        self.minimizer._reset(enabled_passes)

        # Parse the test case and inputs
        test_case = self.minimizer._fuzzer.asm_parser.parse_file(test_case_asm, self.minimizer._fuzzer.generator,
                                                       self.minimizer._fuzzer.elf_parser)
        
        test_case = SynthTestCase.from_test_case(test_case)
        data_main_bin_file = test_case._asm_path[:-16] + "_small.o"
        test_case = synthesizer.map_addresses(test_case, test_case._asm_path[:-16] + ".o", data_main_bin_file)

        # Check if the violation can be reproduced
        violation = self.minimizer._reproduce_org_violation(test_case, inputs)
        if not violation:
            return None, None, None

        # # # Run the input minimization passes
        if self.minimizer._input_passes:
            new_inputs = self.minimizer._run_input_passes(test_case, inputs, violation, input_outdir)

            # Check if the violation can be reproduced with the new inputs
            new_violation = self.minimizer._fuzzer.fuzzing_round(test_case, new_inputs, [])
            if new_violation:
                # Use new inputs in future passes
                inputs = new_inputs
                violation = new_violation

                # Disable boosting from now on:
                # The minimized input sequence is now guaranteed to be boosted
                MALCOS_CONF.inputs_per_class = 1
            else:
                warning("postprocessor", "Non-reproducible input sequence minimization. Reverting")

        # Set the non-violating inputs as the ignore list
        violating_ids = [m.input_id for m in violation.measurements]
        self.minimizer.ignore_list = \
            [i for i in range(len(violation.input_sequence)) if i not in violating_ids]
        self.minimizer._progress.pass_msg(f"Violating input IDs: {violating_ids}")

        if enabled_passes['enable_instruction_pass'] == True:
            # Run the instruction minimization passes
            for attempt in range(n_attempts):
                self.minimizer._progress.global_msg(f"Minimization attempt {attempt + 1}/{n_attempts}")
                old_tc = deepcopy(test_case)
                test_case = self.minimizer._run_instruction_passes(test_case, inputs, violation,
                                                        test_case_outfile)
                if test_case == old_tc:  # break if no progress was made
                    break

            # Run the analysis passes
            test_case = self.minimizer._run_instruction_passes(test_case, inputs, violation, test_case_outfile)

            # Get rid of unused labels
            if enabled_passes.get("enable_label_pass", False):
                self.minimizer._instruction_passes = [LabelRemovalPass]
                test_case = self.minimizer._run_instruction_passes(test_case, inputs, violation,
                                                        test_case_outfile)

            # Store the results
            self.minimizer._progress.pass_start("Storing the results")
            test_case.save(test_case_outfile)
        
        # Re-check the violation on the minimized program: the test case changed, so the
        # violation (and its ctrace, used to select positive examples) must be refreshed
        final_violation = self.minimizer._fuzzer.fuzzing_round(test_case, inputs, [])
        if final_violation is None:
            warning("postprocessor", "The final minimized program no longer reproduces the violation")
            return None, None, None
        return test_case, inputs, final_violation
    
    