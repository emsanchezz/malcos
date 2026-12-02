"""
File: Class Extending Model for Synthesis
"""
from __future__ import annotations
from typing import Dict, List, Set, Tuple
from unicorn import Uc, UcError, UC_HOOK_MEM_READ, \
    UC_HOOK_MEM_WRITE, UC_HOOK_CODE, UC_PROT_NONE, UC_PROT_READ
import copy
import re

from .revizor.traces import CTraceEntry, CTrace
from .revizor.model_unicorn.model import UnicornModel
from .revizor.model_unicorn.tracer import UnicornTracer
from .revizor.model_unicorn.taint_tracker import UnicornTaintTracker
from .revizor.target_desc import TargetDesc
from .revizor.tc_components.instruction import RegisterOp, MemoryOp, ImmediateOp, LabelOp

from .interfaces import ParametricTaintTrackerInterface, Run, ArchState, Observation
from .config import MALCOS_CONF
from .parser import Bs, Expr, Pred

SANDBOX_CODE_SIZE = 3 * 4096


class NotSupportedException(Exception):
    pass

class PARAMETRICTracer(UnicornTracer):
    """
    Only expressions tracer
    """
    post_regs: Dict[str, int]
    traceable: bool = True
    
    #### ********* ####
    run: Run
    post_flag: bool = False
    post_pred_flag: bool = False
    post_regs: Dict[int, int]
    post_operands: Dict[int, int]
    post_eq: Dict[int, int]
    post_and: Dict[int, int]
    post_or: Dict[int, int]
    post_not: Dict[int, int]
    
    contract: List[Expr]
    
    #### ********* ####
    
    etrace: List[List[CTraceEntry]]

    def set_traceable(self, model):
        model.traceable = True
    
    def __init__(self, target_desc: TargetDesc, model: UnicornModel,
                 taint_tracker: UnicornTaintTracker):
        super().__init__(target_desc, model, taint_tracker)
        self.run = Run()
        self.run.observations.append([])
        
        self.post_flag = False
        self.post_pred_flag = False
        self.post_regs = {}
        self.post_and = {}
        self.post_or = {}
        self.post_operands = {}
        self.post_eq = {}
        self.post_not = {}
        
        self.etrace = []
        # For every etrace entry, the index of the traced instruction (state in run.archstates) it
        # belongs to: deferred (POST) entries are appended while tracing the next instruction
        self.etrace_states = []
        self._in_post = False

    def init_trace(self) -> None:
        self.trace = []
        self.etrace = [[] for _ in range(len(self._model.contract))] if len(self._model.contract) > 0 else []
        self.etrace_states = [[] for _ in range(len(self._model.contract))]
        self._in_post = False
        # Reset our Run object.
        self.run = Run()
        self.run.observations.append([])

    def start_instruction(self, instruction):
        super(PARAMETRICTracer,self).start_instruction(instruction)

    def _finalize_instruction(self):
        super(PARAMETRICTracer,self)._finalize_instruction()

    def observe_expression(self, val, model, index):
        # None = the clause observed nothing at this instruction (one entry per clause and
        # instruction, also hashed: see get_trace())
        self.trace.append(CTraceEntry("val", val))
        self.etrace[index].append(CTraceEntry("val", val))
        self.etrace_states[index].append(len(self.run.archstates) - (2 if self._in_post else 1))
        if model.traceable:
                # Add observations that correspond to the contract clauses.
                self.run.observations[-1].append(Observation(val))

    def observe_mem_access(self, access, address, size, value):
        ## No need to do anything here. All observations are produced through instruction hooks
        super(PARAMETRICTracer, self).observe_mem_access(access, address, size, value)
    
    def get_trace(self) -> CTrace:
        """ Return the collected trace in a form of a CTrace object """

        # The None entries (clause not observing anything) are kept and hashed: every clause has an
        # entry at every instruction, so the trace reveals which clause observed a value and at
        # which instruction. Adding a clause only adds entries, i.e., it never makes two
        # distinguishable traces indistinguishable (and it matches the synthesis, which compares
        # the observations instruction by instruction)
        normalized_trace: List[CTraceEntry] = [CTraceEntry(entry.type_, entry.value) for entry in self.trace]
        trace = CTrace(normalized_trace)

        if trace._etraces is None:
            trace._etraces = [[] for _ in range(len(self._model.contract))] if len(self._model.contract) > 0 else []

        # Per-clause traces (contract minimizer), with their Nones as well
        for index, org_entry in enumerate(self.etrace):
            trace._etraces[index] = CTrace([CTraceEntry(entry.type_, entry.value) for entry in org_entry])
        trace._etrace_states = [list(states) for states in self.etrace_states]

        return trace

    def observe_instruction(self, address: int, size: int):
        obs = None
            
        self.set_traceable(self._model)
        if self._model.traceable:
            self.run.observations.append([])
            instr_obj = self._model.state.current_instruction
            
            if (self._model.state.current_instruction.is_instrumentation):
                return
            if (self._model.state.current_instruction.name == 'macro'):
                return

            archstate = self.capture_state(self._model)
            if self.run.archstates:
                if not self.run.archstates[-1].post_regs:
                    self.run.archstates[-1].post_regs = archstate.regs
            archstate.pc = address
            self.run.archstates.append(archstate)
            
            self._model.tracer.run.mem_instrs.append(instr_obj)
            if hasattr(instr_obj, 'opcode'):
                self._model.tracer.run.mem_instrs[-1].opcode = instr_obj.opcode
            elif instr_obj.name == 'jmp':
                self._model.tracer.run.mem_instrs[-1].opcode = 308
            elif instr_obj.name == 'macro':
                self._model.tracer.run.mem_instrs[-1].opcode = 465
            
        # Deferred (POST) observations belong to the previous instruction
        self.eval_post_expr(self._model, address, size)

        for index, expr in enumerate(self._model.contract):
            obs = self.eval_expr(self._model, address, size, expr, index)
            if not obs:
                self.observe_expression(None, self._model, index)

        super(PARAMETRICTracer, self).observe_instruction(address, size)
    
    def read_post_value(self, model: UnicornModel, reg) -> int:
        """ Read a deferred (POST) value: a full register (POST-REG), a (register, offset, width)
        slice of a register operand (POST-OPERAND-VALUE), a 'NOTREG-<val>' constant, or a
        ('SLIDE', hi, lo, value) bit range of any of them (SLIDE over POST-OPERAND-VALUE) """
        if isinstance(reg, tuple) and reg[0] == 'SLIDE':
            _, hi, lo, inner = reg
            return (self.read_post_value(model, inner) >> lo) & ((1 << (hi - lo + 1)) - 1)
        if isinstance(reg, tuple):
            reg, offset, width = reg
            return (model.emulator.reg_read(reg) >> offset) & ((1 << width) - 1)
        if isinstance(reg, str) and reg.startswith('NOTREG'):
            return int(reg.split('--')[-1]) * -1 if '--' in reg else int(reg.split('-')[1])
        return model.emulator.reg_read(reg)

    def eval_post_expr(self, model: UnicornModel, address: int, size: int):
        # The entries observed here belong to the previous instruction (see etrace_states)
        self._in_post = True
        try:
            self._eval_post_expr(model, address, size)
        finally:
            self._in_post = False

    def _eval_post_expr(self, model: UnicornModel, address: int, size: int):
        obs = False
        def evaluate_predicate(pred, index):
            if isinstance(pred, dict):
                if 'pred1' in pred:
                    if isinstance(pred['pred1'], dict): 
                        for key, pred1 in pred['pred1'].items():
                            pred1 = evaluate_predicate(pred1, index)
                    else:
                        pred1 = evaluate_predicate(pred['pred1'], index)
                    if 'pred2' in pred:
                        if isinstance(pred['pred2'], dict):
                            for key, pred2 in pred['pred2'].items():
                                pred2 = evaluate_predicate(pred2, index)
                        else:
                            pred2 = evaluate_predicate(pred['pred2'], index)
                
                elif 'conj_1' in pred:
                    pred1 = evaluate_predicate(pred['conj_1'], index)
                    if 'conj_2' in pred:
                        pred2 = evaluate_predicate(pred['conj_2'], index)
                
                if pred['key'] == 'AND':
                    return pred1 and pred2
                elif pred['key'] == 'OR':
                    return pred1 or pred2
                elif pred['key'] == 'EQ':
                    return pred1 == pred2
                elif pred['key'] == 'NOT':
                    return not pred1
            elif pred == '#t' or pred == True:
                return True
            elif pred == '#f' or pred == False:
                return False
            elif isinstance(pred, bool):
                return pred
            else:
                if hasattr(pred, 'keyword') and isinstance(pred.keyword, str): 
                    if pred.keyword.startswith('POST'):
                        if pred.keyword == 'POST-REG':
                            reg = int(pred.val)
                        else:
                            reg = int(pred.keyword.split('-')[1])
                        conj = model.emulator.reg_read(reg)
                        mask = (1 << int(pred.keyword.split('-')[3])) - 1
                        conj = (conj >> int(pred.keyword.split('-')[2])) & mask
                    else:
                        conj = int(pred.keyword)
                else:
                    conj = self.eval_obs(model, address, pred, index=index) if isinstance(pred, Bs) else pred
                return conj
        
        if model.tracer.post_flag:
            if model.tracer.post_regs:
                for key, reg in model.tracer.post_regs.items():
                    res = model.emulator.reg_read(reg)
                    self.observe_expression(res, model, key)
                    obs = True
                
            if model.tracer.post_operands:
                for key, op in model.tracer.post_operands.items():
                    if op != 'label':
                        if isinstance(op, str): 
                            if op.startswith('NOTREG'):
                                res = int(op.split('--')[-1]) * -1 if '--' in op else int(op.split('-')[1])
                                self.observe_expression(res, model, key)
                                obs = True
                        else:
                            res = self.read_post_value(model, op)
                            self.observe_expression(res, model, key)
                            obs = True
        
        model.tracer.post_flag = False
        model.tracer.post_operands = {}
        model.tracer.post_regs = {}
        
        if model.tracer.post_pred_flag:
            for index, and_pred in model.tracer.post_and.items():
                result = evaluate_predicate(and_pred, index)
                                    
                obs = and_pred['obs']
                if not obs or obs != 0:
                    if and_pred['post-obs']:
                        for key, value in and_pred['post-obs'].items():
                            if value != 'label':
                                if isinstance(value, str): 
                                    if value.startswith('NOTREG'):
                                        obs = int(value.split('--')[-1]) * -1 if '--' in value else int(value.split('-')[1])
                                else:
                                    obs = self.read_post_value(model, value)
                if obs or obs == 0:
                    if result:
                        self.observe_expression(obs, model, index) 
                        obs = True
                    else:
                        self.observe_expression(None, model, index) 
                        obs = True
            
            for index, not_pred in model.tracer.post_not.items():
                result = evaluate_predicate(not_pred, index)
                
                obs = not_pred['obs']
                if not obs or obs != 0:
                    if not_pred['post-obs']:
                        for key, value in not_pred['post-obs'].items():
                            if value != 'label':
                                if isinstance(value, str): 
                                    if value.startswith('NOTREG'):
                                         obs = int(value.split('--')[-1]) * -1 if '--' in value else int(value.split('-')[1])
                                else:
                                    obs = self.read_post_value(model, value)
                if obs or obs == 0:
                    if result:
                        self.observe_expression(obs, model, index)  
                        obs = True
                    else:
                        self.observe_expression(None, model, index) 
                        obs = True
        
            for index, or_pred in model.tracer.post_or.items():
                result = evaluate_predicate(or_pred, index)
                                    
                obs = or_pred['obs']
                if not obs or obs != 0:
                    if or_pred['post-obs']:
                        for key, value in or_pred['post-obs'].items():
                            if value != 'label':
                                if isinstance(value, str): 
                                    if value.startswith('NOTREG'):
                                         obs = int(value.split('--')[-1]) * -1 if '--' in value else int(value.split('-')[1])
                                else:
                                    obs = self.read_post_value(model, value)
                if obs or obs == 0:
                    if result:
                        self.observe_expression(obs, model, index)  
                        obs = True
                    else:
                        self.observe_expression(None, model, index) 
                        obs = True
             
            
            for index, eq in model.tracer.post_eq.items():
                result = evaluate_predicate(eq, index)
                                    
                obs = eq['obs']
                if not obs or obs != 0:
                    if eq['post-obs']:
                        for key, value in eq['post-obs'].items():
                            if value != 'label':
                                if isinstance(value, str): 
                                    if value.startswith('NOTREG'):
                                         obs = int(value.split('--')[-1]) * -1 if '--' in value else int(value.split('-')[1])
                                else:
                                    obs = self.read_post_value(model, value)
                if obs or obs == 0:
                    if result:
                        self.observe_expression(obs, model, index)
                        obs = True
                    else:
                        self.observe_expression(None, model, index) 
                        obs = True
            
        model.tracer.post_pred_flag = False  
        model.tracer.post_and = {} 
        model.tracer.post_or = {}
        model.tracer.post_eq = {}
        model.tracer.post_not = {}
                 
    def eval_expr(self, model: UnicornModel, address: int, size: int, expr: Expr, index: int):
        if (expr.keyword == 'IF'):
            
            pred = expr.pred
            res, post = self.eval_pred(model, address, size, pred, expr, index)

            # Taint the inputs this clause depends on (the predicate always, the observed
            # bitstring only when it can reach the trace, i.e., now or at the next instruction)
            if isinstance(self._taint_tracker, ParametricTaintTrackerInterface):
                self._taint_tracker.taint_expression(expr, bool(res))

            if res and res != 'POST':
                bs = expr.bs
                obs = self.eval_obs(model, address, bs, index=index)
                if obs is not None:
                    self.observe_expression(obs, model, index)   
                    return True         
            return False
 
    
    def eval_pred(self, model: UnicornModel, address: int, size: int, pred: Pred, expr: Expr, index: int):

        # ex: (BOOL #t)
        if (pred.keyword == 'BOOL'):
            return pred.val[0].val, None
        
        # ex: (EQ (obsbs) (obsbs)) 
        elif (pred.keyword == 'EQ'):
            bs1 = pred.val[0]
            bs2 = pred.val[1]
            conj_1_ = None
            conj_2_ = None

            if bs1.keyword.startswith('POST'):
                conj_1_ = copy.deepcopy(bs1)
                if (bs1.keyword == 'POST-OPERAND-VALUE'):
                    val = int(bs1.val)
                    explicit_operands = model.state.current_instruction.operands.copy()
                    implicit_operands = model.state.current_instruction.implicit_operands.copy()
                    explicit_operands += implicit_operands 
                    operands =  explicit_operands
                    
                    if (len(operands) > val):
                        op_val = operands[val]
                        
                        if (op_val.__class__.__name__ == 'RegisterOp'):
                            reg_name = op_val.value.upper()
                            if reg_name in MALCOS_CONF.register_map:
                                parent_reg = MALCOS_CONF.register_map[reg_name].lower()
                                offset, width = self.get_register_info(reg_name)
                                reg_idx = {i for i in MALCOS_CONF.registers if MALCOS_CONF.registers[i] == parent_reg}
                                reg_val = reg_idx.pop()
                                conj_1_.keyword = conj_1_.keyword.replace('POST-OPERAND-VALUE', f'POST-{reg_val}-{offset}-{width}')
                        
                        elif (op_val.__class__.__name__ == 'MemoryOp'):
                                value_ra = None
                                value_rb = None
                                if '+' in op_val.value:
                                    ra, rb = re.split(r'\s*\+\s*', op_val.value)
                                else:
                                    ra = op_val.value
                                    rb = None
                                for idx, reg in enumerate(self.run.archstates[-1].regs):
                                    reg_idx = MALCOS_CONF.map_reg(idx)
                                    reg_name = MALCOS_CONF.registers.get(reg_idx)
                                    if reg_name == ra:
                                        value_ra = reg
                                    if reg_name == rb:
                                        value_rb = reg 
                                    if rb == None:
                                        value_rb = 0
                                if value_ra is not None and value_rb is not None:
                                    reg_val = value_ra + value_rb
                                conj_1_.keyword = conj_1_.keyword.replace('POST-OPERAND-VALUE', f'{reg_val}')
                        
                        elif (op_val.__class__.__name__ == 'ImmediateOp'):
                            if op_val.value.startswith('0b'):
                                res = int(op_val.value, 2)
                            else:
                                res = int(op_val.value)
                            conj_1_.keyword = conj_1_.keyword.replace('POST-OPERAND-VALUE', f'{res}')
                        
                        else:
                            return False, None
                
                else:
                    val = int(bs1.val)
                    if (-1 < val < 8):
                        reg_val = MALCOS_CONF.map_reg(val)  
                    conj_1_.keyword = re.sub(r'POST-[\w-]+', f'POST-{reg_val}-0-64', conj_1_.keyword)
                if conj_1_ is not None:
                    model.tracer.post_pred_flag = True
                    conj_1 = 'POST'
                else:
                    return False, None
 
            else:
                conj_1 = self.eval_obs(model, address, bs1, index=index)
            if conj_1 is None:
                return False, None
            
            if bs2.keyword.startswith('POST'):
                conj_2_ = copy.deepcopy(bs2)
                if (bs2.keyword == 'POST-OPERAND-VALUE'):
                    val = int(bs2.val)
                    explicit_operands = model.state.current_instruction.operands.copy()
                    implicit_operands = model.state.current_instruction.implicit_operands.copy()
                    explicit_operands += implicit_operands 
                    operands =  explicit_operands
                    
                    if (len(operands) > val):
                        op_val = operands[val]
                        
                        if (op_val.__class__.__name__ == 'RegisterOp'):
                            reg_name = op_val.value.upper()
                            if reg_name in MALCOS_CONF.register_map:
                                parent_reg = MALCOS_CONF.register_map[reg_name].lower()
                                offset, width = self.get_register_info(reg_name)
                                reg_idx = {i for i in MALCOS_CONF.registers if MALCOS_CONF.registers[i] == parent_reg}
                                reg_val = reg_idx.pop()
                                conj_2_.keyword = conj_2_.keyword.replace('POST-OPERAND-VALUE', f'POST-{reg_val}-{offset}-{width}')
                        
                        elif (op_val.__class__.__name__ == 'MemoryOp'):
                                value_ra = None
                                value_rb = None
                                if '+' in op_val.value:
                                    ra, rb = re.split(r'\s*\+\s*', op_val.value)
                                else:
                                    ra = op_val.value
                                    rb = None
                                for idx, reg in enumerate(self.run.archstates[-1].regs):
                                    reg_idx = MALCOS_CONF.map_reg(idx)
                                    reg_name = MALCOS_CONF.registers.get(reg_idx)
                                    if reg_name == ra:
                                        value_ra = reg
                                    if reg_name == rb:
                                        value_rb = reg 
                                    if rb == None:
                                        value_rb = 0
                                if value_ra is not None and value_rb is not None:
                                    reg_val = value_ra + value_rb
                                conj_2_.keyword = conj_2_.keyword.replace('POST-OPERAND-VALUE', f'{reg_val}')
                        
                        elif (op_val.__class__.__name__ == 'ImmediateOp'):
                            if op_val.value.startswith('0b'):
                                res = int(op_val.value, 2)
                            else:
                                res = int(op_val.value)
                            conj_2_.keyword = conj_2_.keyword.replace('POST-OPERAND-VALUE', f'{res}')
                        
                        else:
                            return False, None
                
                else:
                    val = int(bs2.val)
                    if (-1 < val < 8):
                        reg_val = MALCOS_CONF.map_reg(val)  
                    conj_2_.keyword = re.sub(r'POST-[\w-]+', f'POST-{reg_val}-0-64', conj_2_.keyword)
                if conj_2_ is not None:
                    model.tracer.post_pred_flag = True
                    conj_2 = 'POST'
                else:
                    return False, None
 
            else:
                conj_2 = self.eval_obs(model, address, bs2, index=index)
            if conj_2 is None:
                return False, None

            if conj_1 == 'POST' or conj_2 == 'POST':
                post_regs = len(model.tracer.post_regs)
                post_operands = len(model.tracer.post_operands)
                obs_result = self.eval_obs(model, address, expr.bs, index=index)

                if len(model.tracer.post_regs) > post_regs:
                    post_obs = {key: model.tracer.post_regs.pop(key) for key in [next(reversed(model.tracer.post_regs))]}
                elif len(model.tracer.post_operands) > post_operands:
                    post_obs = {key: model.tracer.post_operands.pop(key) for key in [next(reversed(model.tracer.post_operands))]}
                else:
                    post_obs = None
                eq_dict = {
                    'conj_1': conj_1 if conj_1 != 'POST' else conj_1_,
                    'conj_2': conj_2 if conj_2 != 'POST' else conj_2_,
                    'obs': obs_result,
                    'post-obs': post_obs,
                    'key': 'EQ'
                }
                model.tracer.post_eq[index] = eq_dict
                return 'POST', model.tracer.post_eq
            
            if (conj_1 == conj_2): 
                return True, None
            else: 
                return False, None
        
        # ex: (AND (pred) (pred))
        elif (pred.keyword == 'AND'):
            pred1, post_1 = self.eval_pred(model, address, size, pred.val[0], expr, index)
            pred_1 = {key: post_1[key] for key in [next(reversed(post_1))]} if pred1 == 'POST' else pred1
            if not pred1:
                return False, None
            pred2, post_2 = self.eval_pred(model, address, size, pred.val[1], expr, index)
            pred_2 = {key: post_2[key] for key in [next(reversed(post_2))]} if pred2 == 'POST' else pred2
                  
            post_regs = len(model.tracer.post_regs)
            post_operands = len(model.tracer.post_operands)
            obs_result = self.eval_obs(model, address, expr.bs, index=index)

            if len(model.tracer.post_regs) > post_regs:
                post_obs = {key: model.tracer.post_regs.pop(key) for key in [next(reversed(model.tracer.post_regs))]}
            elif len(model.tracer.post_operands) > post_operands:
                post_obs = {key: model.tracer.post_operands.pop(key) for key in [next(reversed(model.tracer.post_operands))]}
            else:
                post_obs = None
            and_dict = {
                'pred1': pred_1,
                'pred2': pred_2,
                'obs': obs_result,
                'post-obs': post_obs,
                'key': 'AND'
            }
            
            if pred1 == 'POST' and pred2 == 'POST':
                last_key = next(reversed(post_2))
                if post_2[last_key]['key'] == 'OR':
                    model.tracer.post_or.popitem()
                elif post_2[last_key]['key'] == 'EQ':
                    model.tracer.post_eq.popitem()
                elif post_2[last_key]['key'] == 'AND':
                    model.tracer.post_and.popitem()
                elif post_2[last_key]['key'] == 'NOT':
                    model.tracer.post_not.popitem()
                
                model.tracer.post_and[index] = and_dict
                
                if model.tracer.post_and:
                    return 'POST', model.tracer.post_and
                    
            elif pred1 == 'POST' or pred2 == 'POST':
                post = post_1 if pred2 != 'POST' else post_2
                last_key = next(reversed(post_1)) if pred2 != 'POST' else next(reversed(post_2))
                if post[last_key]['key'] == 'OR':
                    model.tracer.post_or.popitem()
                elif post[last_key]['key'] == 'EQ':
                    model.tracer.post_eq.popitem()
                elif post[last_key]['key'] == 'AND':
                    model.tracer.post_and.popitem()
                elif post[last_key]['key'] == 'NOT':
                    model.tracer.post_not.popitem()
                
                model.tracer.post_and[index] = and_dict
                
                if model.tracer.post_and:
                    return 'POST', model.tracer.post_and
            
            return pred1 and pred2, None
        
        # ex: (NOT (pred))
        elif (pred.keyword == 'NOT'):
            pred1, post_1 = self.eval_pred(model, address, size, pred.val[0], expr, index)
            pred_1 = {key: post_1[key] for key in [next(reversed(post_1))]} if pred1 == 'POST' else pred1

            post_regs = len(model.tracer.post_regs)
            post_operands = len(model.tracer.post_operands)
            obs_result = self.eval_obs(model, address, expr.bs, index=index)
            
            if len(model.tracer.post_regs) > post_regs:
                post_obs = {key: model.tracer.post_regs.pop(key) for key in [next(reversed(model.tracer.post_regs))]}
            elif len(model.tracer.post_operands) > post_operands:
                post_obs = {key: model.tracer.post_operands.pop(key) for key in [next(reversed(model.tracer.post_operands))]}
            else:
                post_obs = None
                
            not_dict = {
                'pred1': pred_1,
                'obs': obs_result,
                'post-obs': post_obs,
                'key': 'NOT'
            }
            
            if pred1 == 'POST':
                last_key = next(reversed(post_1))
                if post_1[last_key]['key'] == 'OR':
                    model.tracer.post_or.popitem()
                elif post_1[last_key]['key'] == 'EQ':
                    model.tracer.post_eq.popitem()
                elif post_1[last_key]['key'] == 'AND':
                    model.tracer.post_and.popitem()
                elif post_1[last_key]['key'] == 'NOT':
                    model.tracer.post_not.popitem()
                
                model.tracer.post_not[index] = not_dict
                
                if model.tracer.post_not:
                    return 'POST', model.tracer.post_not
            
            return not pred1 , None
        
        #ex: (OR (pred) (pred))
        elif (pred.keyword == 'OR'):
            pred1, post_1 = self.eval_pred(model, address, size, pred.val[0], expr, index)
            pred_1 = {key: post_1[key] for key in [next(reversed(post_1))]} if pred1 == 'POST' else pred1
            pred2, post_2 = self.eval_pred(model, address, size, pred.val[1], expr, index)
            pred_2 = {key: post_2[key] for key in [next(reversed(post_2))]} if pred2 == 'POST' else pred2

            post_regs = len(model.tracer.post_regs)
            post_operands = len(model.tracer.post_operands)
            obs_result = self.eval_obs(model, address, expr.bs, index=index)

            if len(model.tracer.post_regs) > post_regs:
                post_obs = {key: model.tracer.post_regs.pop(key) for key in [next(reversed(model.tracer.post_regs))]}
            elif len(model.tracer.post_operands) > post_operands:
                post_obs = {key: model.tracer.post_operands.pop(key) for key in [next(reversed(model.tracer.post_operands))]}
            else:
                post_obs = None

            or_dict = {
                'pred1': pred_1,
                'pred2': pred_2,
                'obs': obs_result,
                'post-obs': post_obs,
                'key': 'OR'
            }
            
            if pred1 == 'POST' and pred2 == 'POST':
                last_key = next(reversed(post_2))
                if post_2[last_key]['key'] == 'OR':
                    model.tracer.post_or.popitem()
                elif post_2[last_key]['key'] == 'EQ':
                    model.tracer.post_eq.popitem()
                elif post_2[last_key]['key'] == 'AND':
                    model.tracer.post_and.popitem()
                elif post_2[last_key]['key'] == 'NOT':
                    model.tracer.post_not.popitem()
                
                model.tracer.post_or[index] = or_dict
                
                if model.tracer.post_or:
                    return 'POST', model.tracer.post_or
                    
            elif pred1 == 'POST' or pred2 == 'POST':
                post = post_1 if pred2 != 'POST' else post_2
                last_key = next(reversed(post_1)) if pred2 != 'POST' else next(reversed(post_2))
                if post[last_key]['key'] == 'OR':
                    model.tracer.post_or.popitem()
                elif post[last_key]['key'] == 'EQ':
                    model.tracer.post_eq.popitem()
                elif post[last_key]['key'] == 'AND':
                    model.tracer.post_and.popitem()
                elif post[last_key]['key'] == 'NOT':
                    model.tracer.post_not.popitem()
                
                model.tracer.post_or[index] = or_dict
                
                if model.tracer.post_or:
                    return 'POST', model.tracer.post_or
            
            return pred1 or pred2, None
        else:
            raise NotSupportedException(f"Predicate {pred} is not supported.") #type: ignore


    def eval_obs(self, model: UnicornModel, address: int, *bs: Bs, index: int):
        bs_type = bs[0]
        explicit_operands = model.state.current_instruction.operands.copy()
        implicit_operands = model.state.current_instruction.implicit_operands.copy()

        explicit_operands += implicit_operands 
        operands =  explicit_operands
        
        value_ra = None
        value_rb = None
        
        if (bs_type.keyword == 'REG'):
            val = int(bs[0].val)
            if (-1 < val < 8):
                reg = MALCOS_CONF.map_reg(val)
                if reg:
                    res = model.emulator.reg_read(reg)
                    return res
                else:
                    pass
            else:
                raise NotImplementedError(f"Register {val} is not supported.")
        
        elif (bs_type.keyword == 'POST-REG'):
            val = int(bs[0].val)
            if (-1 < val < 8):
                reg = MALCOS_CONF.map_reg(val)
                if reg or reg == 0:
                    self.post_flag = True
                    self.post_regs[index] = reg
        
        elif (bs_type.keyword == 'BS'):
            val = bs[0].val
            val = val.split()[1]
            val = val.split("#x")[1]
            dec_val = int(val, 16)
            return dec_val
        
        elif (bs_type.keyword == 'POST-OPERAND-VALUE'):
            val = int(bs[0].val)
            
            if (len(operands) > val):
                op_val = operands[val]
                
                if op_val.__class__.__name__ == 'LabelOp':
                    self.post_flag = True
                    self.post_operands[index] = 'label'

                if op_val.__class__.__name__ == 'ImmediateOp':
                    res = None
                    if op_val.value.startswith('0b'):
                        res = int(op_val.value, 2)
                    else:
                        res = int(op_val.value)
                    if res is not None:
                        self.post_flag = True
                        self.post_operands[index] = 'NOTREG-'+str(res)
            
                if (op_val.__class__.__name__ == 'RegisterOp'):
                    reg_name = op_val.value.upper()
                    if reg_name in MALCOS_CONF.register_map:
                        parent_reg = MALCOS_CONF.register_map[reg_name].lower()
                        offset, width = self.get_register_info(reg_name)
                        reg_idx = {i for i in MALCOS_CONF.registers if MALCOS_CONF.registers[i] == parent_reg}
                        reg_val = reg_idx.pop()
                        if reg_val or reg_val == 0:
                            self.post_flag = True
                            # Store the slice too: the value is read (and masked) after the
                            # instruction, see read_post_value
                            self.post_operands[index] = (reg_val, offset, width)
                        
                if (op_val.__class__.__name__ == 'MemoryOp'):
                    value_ra = None
                    value_rb = None
                    if '+' in op_val.value:
                        ra, rb = re.split(r'\s*\+\s*', op_val.value)
                    else:
                        ra = op_val.value
                        rb = None
                    for idx, reg in enumerate(self.run.archstates[-1].regs):
                        reg_idx = MALCOS_CONF.map_reg(idx)
                        reg_name = MALCOS_CONF.registers.get(reg_idx)
                        if reg_name == ra:
                            value_ra = reg
                        if reg_name == rb:
                            value_rb = reg 
                        if rb == None:
                            value_rb = 0

                    if value_ra is not None and value_rb is not None:
                        val = value_ra + value_rb
                        self.post_flag = True
                        self.post_operands[index] = 'NOTREG-'+str(val)
        
        elif (bs_type.keyword == 'OPERAND-VALUE'):
            val = int(bs[0].val)

            if (len(operands) > val):
                op_val = operands[val]

                if op_val.__class__.__name__ == 'LabelOp':
                    return 'label'

                elif op_val.__class__.__name__ == 'ImmediateOp':
                    if op_val.value.startswith('0b'):
                        res = int(op_val.value, 2)
                    else:
                        res = int(op_val.value)
                    return res
                elif (op_val.__class__.__name__ == 'RegisterOp'):
                    reg_name = op_val.value.upper()
                    if reg_name in MALCOS_CONF.register_map:
                        parent_reg = MALCOS_CONF.register_map[reg_name].lower()
                        
                        # Obtenemos offset y width basado en el nombre (BL, BH, etc.)
                        offset, width = self.get_register_info(reg_name)
                        
                        reg_idx = {i for i in MALCOS_CONF.registers if MALCOS_CONF.registers[i] == parent_reg}
                        full_val = model.emulator.reg_read(reg_idx.pop())
                        
                        # Aplicamos la fórmula con el offset detectado
                        mask = (1 << width) - 1
                        return (full_val >> offset) & mask
                        
                elif (op_val.__class__.__name__ == 'POST-REG'): 
                    reg = self.target_desc.gpr_normalized[MALCOS_CONF.registers[MALCOS_CONF.map_reg(int(bs.val))].upper()]
                    self.post_regs.append(reg)

                elif op_val.__class__.__name__ == 'MemoryOp':
                    value_ra = None
                    value_rb = None
                    if '+' in op_val.value:
                        ra, rb = re.split(r'\s*\+\s*', op_val.value)
                    else:
                        ra = op_val.value
                        rb = None
                    for idx, reg in enumerate(self.run.archstates[-1].regs):
                        reg_idx = MALCOS_CONF.map_reg(idx)
                        reg_name = MALCOS_CONF.registers.get(reg_idx)
                        if reg_name == ra:
                            value_ra = reg
                        if reg_name == rb:
                            value_rb = reg 
                        if rb == None:
                            value_rb = 0

                    if value_ra is not None and value_rb is not None:
                        val = value_ra + value_rb
                        return val
                else:
                    pass
            else:
                pass
        
        elif (bs_type.keyword == 'OPERAND-TYPE'):
            val = int(bs[0].val)

            if (len(operands) > val):
                op_val = operands[val]
                res = op_val.__class__.__name__
                res_mapped_value = MALCOS_CONF.OPtypes_map.get(res, None)  # Default to None if not found
                if res_mapped_value:
                    return res_mapped_value

        elif (bs_type.keyword == 'OPERAND-ACCESS'):
            val = int(bs[0].val)

            if (len(operands) > val):
                op_val = operands[val]
                if not hasattr(op_val, "access"):
                    return None
                op_access = op_val.access
                if op_access in MALCOS_CONF.OPaccess_map:
                    op_access = MALCOS_CONF.OPaccess_map[op_access]
                    return op_access

        elif (bs_type.keyword == 'OPCODE'):
            op = self.run.archstates[-1].opcode
            return op  
        
        elif (bs_type.keyword == 'SLIDE'):
            bs_slice = bs_type.bitstring[1]
            full_bs = self.eval_obs(model, address, bs_slice, index=index)                
            if (full_bs or full_bs == 0) and full_bs != 'label':
                mask_bits = int(bs_type.bitstring[0]) - int(bs_type.val) + 1 
                mask = ((1 << mask_bits) -1) << int(bs_type.val) 
                res = (full_bs & mask) >> int(bs_type.val)
                return res

            # POST operand: its value is only read at the next instruction, so defer the
            # bit range too (applied in read_post_value)
            if bs_slice.keyword == 'POST-OPERAND-VALUE' and self.post_operands.get(index, 'label') != 'label':
                self.post_operands[index] = ('SLIDE', int(bs_type.bitstring[0]), int(bs_type.val),
                                             self.post_operands[index])

    def get_register_info(self, reg_name):
        reg_name = reg_name.upper()
        
        # 1. Caso especial: Registros "High" (AH, BH, CH, DH)
        if reg_name in ['AH', 'BH', 'CH', 'DH']:
            return 8, 8  # offset 8, width 8
        
        # 2. Registros de 8 bits "Low" (AL, BL, CL, DL, SIL, DIL...)
        if reg_name.endswith('L') or reg_name in ['SIL', 'DIL', 'BPL', 'SPL']:
            return 0, 8  # offset 0, width 8
            
        # 3. Registros de 16 bits (AX, BX, CX, DX, SI, DI...)
        if len(reg_name) == 2 or (len(reg_name) == 3 and reg_name.startswith('R') and reg_name.endswith('W')):
            return 0, 16
            
        # 4. Registros de 32 bits (EAX, EBX, R8D, R9D...)
        if reg_name.startswith('E') or reg_name.endswith('D'):
            return 0, 32
            
        # 5. Registros de 64 bits (RAX, RBX, R8, R9...)
        return 0, 64
    
    def capture_state(self, model):
        archstate = ArchState()
        registers = MALCOS_CONF.registers.keys()  # 16 registers (now matching above, extras commented out).
        archstate.regs = [int(model.emulator.reg_read(reg)) for reg in registers]
        if hasattr(model.state.current_instruction, 'opcode'):
            archstate.opcode = model.state.current_instruction.opcode
        elif model.state.current_instruction.name == 'jmp':
            archstate.opcode = 308
        elif model.state.current_instruction.name == 'macro':
            archstate.opcode = 465
        return archstate

class ParametricTaintTracker(ParametricTaintTrackerInterface):
    """
    Taint tracker for the parametric contracts traced by PARAMETRICTracer
        PARAMETRICTracer.eval_expr -> taint_expression
        PARAMETRICTracer.eval_pred -> taint_predicate
        PARAMETRICTracer.eval_obs  -> taint_bitstring (also covers the POST-* cases of eval_pred)
    """
    STATUS_FLAGS = ["CF", "PF", "AF", "ZF", "SF", "OF", "DF"]

    _pre_flag_deps: Dict[str, Set[str]]
    _pending_pre: Set[str]
    _pending_post: Set[str]

    def reset(self) -> None:
        super().reset()
        self._pre_flag_deps = {}
        self._pending_pre = set()
        self._pending_post = set()

    def track_instruction(self, instruction) -> None:
        if not self._enable_tracking:
            return
        if self._instruction:
            self._finalize_instruction()
        # super() replaces (does not mutate) the sets of overwritten flags -> shallow copy is enough
        self._pre_flag_deps = dict(self._dependencies.flag)
        super().track_instruction(instruction)

    def _resolve(self, labels: Set[str], flag_deps: Dict[str, Set[str]]) -> None:
        for label in labels:
            if label in self.STATUS_FLAGS:
                self._tainted_labels.update(flag_deps.get(label, {label}))
            elif label.startswith("0x"):
                self._tainted_labels.update(self._dependencies.mem.get(label, {label}))
            else:
                self._tainted_labels.update(self._dependencies.reg.get(label, {label}))

    def _finalize_instruction(self) -> None:
        self._resolve(self._pending_pre, self._pre_flag_deps)
        super()._finalize_instruction()
        self._resolve(self._pending_post, self._dependencies.flag)
        self._pending_pre = set()
        self._pending_post = set()

    # ----------------------------------------------------------------------------------------------
    # Mirror of PARAMETRICTracer.eval_expr
    def taint_expression(self, expr: Expr, pred_holds: bool = True) -> None:
        """
        Taint the inputs that clause `expr` exposes at the current instruction.
        :param expr: the (IF pred bs) clause
        :param pred_holds: result of eval_pred (True or 'POST' -> the bitstring may be observed)
        """
        if not self._enable_tracking or not self._instruction:
            return
        if expr.keyword != 'IF':
            return

        # Every traced instruction appends an entry per clause, so the trace length (and which
        # instructions are evaluated) depends on the control flow -> same as revizor's `pc` taint
        self._pending_taint.add("RIP")

        # The predicate decides whether the entry is the observed value or None -> always taint.
        # NOTE: eval_pred short-circuits AND/OR; tainting both sides is a safe over-approximation
        self.taint_predicate(expr.pred)

        if pred_holds:
            self.taint_bitstring(expr.bs)

    # ----------------------------------------------------------------------------------------------
    # Mirror of PARAMETRICTracer.eval_pred
    def taint_predicate(self, pred: Pred) -> None:
        # ex: (BOOL #t)
        if pred.keyword == 'BOOL':
            pass  # constants do not taint

        # ex: (EQ (obsbs) (obsbs))
        elif pred.keyword == 'EQ':
            self.taint_bitstring(pred.val[0])
            self.taint_bitstring(pred.val[1])

        # ex: (AND (pred) (pred))
        elif pred.keyword == 'AND':
            self.taint_predicate(pred.val[0])
            self.taint_predicate(pred.val[1])

        # ex: (NOT (pred))
        elif pred.keyword == 'NOT':
            self.taint_predicate(pred.val[0])

        # ex: (OR (pred) (pred))
        elif pred.keyword == 'OR':
            self.taint_predicate(pred.val[0])
            self.taint_predicate(pred.val[1])

        else:
            raise NotSupportedException(f"Predicate {pred} is not supported.")

    # ----------------------------------------------------------------------------------------------
    # Mirror of PARAMETRICTracer.eval_obs
    def taint_bitstring(self, bs: Bs) -> None:
        inst = self._instruction.inst
        operands = inst.operands + inst.implicit_operands

        # ex: (BS (bv #x0 64)) -> constants do not taint
        if bs.keyword == 'BS':
            return

        # ex: (REG 0), (POST-REG 0)
        if bs.keyword in ('REG', 'POST-REG'):
            self._taint_register_index(int(bs.val), post=(bs.keyword == 'POST-REG'))

        # ex: (OPERAND-VALUE 0), (POST-OPERAND-VALUE 0)
        elif bs.keyword in ('OPERAND-VALUE', 'POST-OPERAND-VALUE'):
            self._taint_operand_value(operands, int(bs.val),
                                      post=(bs.keyword == 'POST-OPERAND-VALUE'))

        # ex: (OPCODE 0), (OPERAND-TYPE 0), (OPERAND-ACCESS 0)
        # static properties of the executed instruction -> depend only on the control flow
        elif bs.keyword in ('OPCODE', 'OPERAND-TYPE', 'OPERAND-ACCESS'):
            self._pending_taint.add("RIP")

        # ex: (SLIDE hi lo (bs)), (SLIDE OPERAND-VALUE n)
        elif bs.keyword == 'SLIDE':
            inner = bs.bitstring[-1] if bs.bitstring else None
            if isinstance(inner, Bs):
                self.taint_bitstring(inner)
            elif bs.val == 'OPERAND-VALUE' and inner is not None:
                self._taint_operand_value(operands, int(inner), post=False)

        # OPERAND, OPERAND-CLASS, PC: eval_obs returns None for them, so they never reach the
        # trace and never make a predicate true -> nothing to taint

    def _taint_register_index(self, index: int, post: bool) -> None:
        """ Taint the register at contract index `index` (same mapping as eval_obs) """
        if not -1 < index < 8:
            return
        pending = self._pending_post if post else self._pending_pre
        name = MALCOS_CONF.registers.get(MALCOS_CONF.map_reg(index))
        if name == 'eflags':
            pending.update(self.STATUS_FLAGS)
        elif name == 'pc':
            self._pending_taint.add("RIP")
        elif name in self._target_desc.reg_normalized:
            pending.add(self._target_desc.reg_normalized[name])

    def _taint_operand_value(self, operands: list, index: int, post: bool) -> None:
        """ Taint the value of operand `index` (same cases as eval_obs) """
        if index >= len(operands):
            return
        op = operands[index]
        if isinstance(op, RegisterOp):
            label = self._target_desc.reg_normalized.get(op.value)
            if label:
                (self._pending_post if post else self._pending_pre).add(label)
        elif isinstance(op, MemoryOp):
            # the tracer observes the address, computed from the pre-state address registers
            # (also for POST-OPERAND-VALUE: eval_obs reads them from run.archstates[-1])
            for sub_op in re.split(r'\+|-|\*| ', op.value):
                if sub_op in self._target_desc.reg_normalized:
                    self._pending_pre.add(self._target_desc.reg_normalized[sub_op])
        elif isinstance(op, (ImmediateOp, LabelOp)):
            self._pending_taint.add("RIP")  # fixed by the executed instruction
