import shutil
from pathlib import Path
import re
import os
from pyparsing import nestedExpr
from .config import MALCOS_CONF 

class Refiner:
    filename: str
    work_dir: str
    depth: int

    def __init__(self, filename, work_dir, depth):
        self.filename = filename
        self.work_dir = work_dir
        self.depth = int(depth)
        self.add_core()

    def add_core(self):
        Path(self.work_dir).mkdir(exist_ok=True)
        core_path = MALCOS_CONF.core_file
        shutil.copy2(core_path, self.work_dir + "/" + self.filename)
        # Copy dependencies too.
        shutil.copy("./malcosX86/malcos/core_files/utils.rkt", self.work_dir)

    def get_xstate_name(self, rid, xid):
        return "{0}_{1}".format(self.get_run_name(rid), str(xid))

    def get_run_name(self, rid):
        return "r{0}".format(str(rid))

    def filter_instrs(self, instr):
        return instr.name

    """
        Separate method for generating Rosette structures for architecture states.
    """
    def map(self, run):
        def model(rid, xid, xstate, instrs, opcode, run):
            def optype(xid, instrs, xstate, register_map):
                operand_dict_list = []

                if xstate.pc is None: # final state
                    return []
                n = 0
                for operand in (instrs[xid].operands + instrs[xid].implicit_operands):
                    if operand.__class__.__name__ in ("LabelOp", "FlagsOp", "AgenOp"):
                        continue
                    
                    op_type = f"(OPERAND-TYPE (bv {MALCOS_CONF.OPtypes_map[operand.__class__.__name__]} (bitvector 64)));\t {operand.__class__.__name__}"
                    op_value = opvalue(operand, xstate, register_map) if operand.__class__.__name__ in ("RegisterOp", "MemoryOp", "ImmediateOp") else f"(OPERAND-VALUE (bv 0 (bitvector 64)));\t  {operand.__class__.__name__}"
                    op_post_value = post_opvalue(operand, xstate, register_map, instrs[xid], op_value) if operand.__class__.__name__ == "RegisterOp" else op_value.replace("OPERAND-VALUE", "POST-OPERAND-VALUE")
                    op_access = opaccess(operand)
                    op_class = f"(OPERAND-CLASS (bv {11 if operand in instrs[xid].implicit_operands else 12} (bitvector 64)));\t {'implicit' if operand in instrs[xid].implicit_operands else 'explicit'}"
                    n += 1
                    operand_dict = {
                        'type': op_type,
                        'value': op_value,
                        'post_value': op_post_value,
                        'access': op_access,
                        'class': op_class
                    }

                    operand_dict_list.append(operand_dict)

                if not operand_dict_list:
                    return []

                return operand_dict_list

            def post_opvalue(operand, xstate, register_map, instr, opval):
                if operand.__class__.__name__ == "RegisterOp" and operand.value.upper() in register_map:
                    # 1. Identificamos el nombre solicitado (ej: "BL") y su padre (ej: "rbx")
                    requested_reg_name = operand.value.upper()
                    parent_register = MALCOS_CONF.register_map[requested_reg_name].lower()
                    
                    def get_register_info(reg_name):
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
                    
                    # 2. Obtenemos la "receta" de recorte (offset y width)
                    offset, width = get_register_info(requested_reg_name)

                    def find_reg_value(regs, error_label=""):
                        for idx, reg_val_64 in enumerate(regs):
                            reg_idx = MALCOS_CONF.map_reg(idx)
                            reg_name_in_config = MALCOS_CONF.registers.get(reg_idx)
                            
                            if reg_name_in_config == parent_register:
                                # --- AQUÍ LA ADAPTACIÓN ---
                                # Aplicamos el desplazamiento y la máscara al valor de 64 bits
                                mask = (1 << width) - 1
                                final_val = (reg_val_64 >> offset) & mask
                                
                                # Devolvemos el bitvector con el tamaño (width) correcto
                                return f"(POST-OPERAND-VALUE (bv {final_val} (bitvector 64)));\t {error_label}RegisterOp {requested_reg_name}"
                        return None

                    # Primero intenta en post_regs, luego en regs
                    res = find_reg_value(xstate.post_regs) or find_reg_value(xstate.regs, "ERROR ")
                    if res:
                        return res


            def opvalue(operand, xstate, register_map):
                operand_type = operand.__class__.__name__

                if operand_type == "RegisterOp":  # REG
                    if operand.value.upper() in register_map:
                        requested_reg_name = operand.value.upper()
                        # Obtenemos el registro padre (ej: 'rbx')
                        parent_register = register_map[requested_reg_name].lower()
                        
                        # Obtenemos la info de recorte según el nombre (BL, EAX, etc.)
                        def get_register_info(reg_name):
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
                        offset, width = get_register_info(requested_reg_name)

                        for idx, reg_val_64 in enumerate(xstate.regs):
                            reg_idx = MALCOS_CONF.map_reg(idx)
                            reg_name_in_config = MALCOS_CONF.registers.get(reg_idx)

                            if reg_idx == 41:
                                continue  # Skip this index

                            # Comparamos con el padre, pero operamos sobre el hijo
                            if reg_name_in_config and reg_name_in_config.lower() == parent_register:
                                # Aplicamos máscara y desplazamiento
                                mask = (1 << width) - 1
                                final_val = (reg_val_64 >> offset) & mask
                                
                                return f"(OPERAND-VALUE (bv {final_val} (bitvector 64)));\t {operand_type} {requested_reg_name}"

                    # Si no se encuentra, devolvemos 0 con el tamaño que pida el registro (si existe) o 64 por defecto
                    _, width_default = get_register_info(operand.value.upper()) if operand.value.upper() in register_map else (0, 64)
                    return f"(OPERAND-VALUE (bv 0 (bitvector {width_default})));\t {operand_type} {operand.value}"

                elif operand_type == "MemoryOp":  # MEM
                    try:
                        ra, rb = re.split(r'\s*\+\s*', operand.value)  # Split safely with regex
                        value_ra = value_rb = None

                        for idx, reg in enumerate(xstate.regs):
                            reg_idx = MALCOS_CONF.map_reg(idx)
                            reg_name = MALCOS_CONF.registers.get(reg_idx)

                            if reg_name == ra:
                                value_ra = reg
                            if reg_name == rb:
                                value_rb = reg

                        if value_ra is not None and value_rb is not None:
                            return f"(OPERAND-VALUE (bv {value_ra + value_rb} (bitvector 64)));\t {operand_type} {operand.value}"
                    except ValueError:  # Catch incorrect splitting (single register case)
                        for idx, reg in enumerate(xstate.regs):
                            reg_idx = MALCOS_CONF.map_reg(idx)
                            reg_name = MALCOS_CONF.registers.get(reg_idx)

                            if reg_name == operand.value:
                                return f"(OPERAND-VALUE (bv {reg} (bitvector 64)));\t {operand_type} {operand.value}"

                    return f"(OPERAND-VALUE (bv 0 (bitvector 64)));\t  {operand_type} {operand.value}"

                elif operand_type == "ImmediateOp":  # IMM
                    def convert_to_decimal(value):
                        try:
                            if value.startswith("0b"):  # Binary
                                return int(value, 2)
                            elif value.startswith("#x"):  # Hexadecimal
                                return int(value, 16)
                            else:  # Decimal
                                return int(value, 0)
                        except ValueError:
                            return 0  # Default to 0 if conversion fails

                    conv = convert_to_decimal(operand.value)
                    return f"(OPERAND-VALUE (bv {conv} (bitvector 64)));\t {operand_type}"

                return None  # Explicitly return None if no case matches


            def opaccess(operand):
                access_value = MALCOS_CONF.OPaccess_map.get(getattr(operand, 'access', 0), 0)  
                access_str = getattr(operand, 'access', None)
                return f"(OPERAND-ACCESS (bv {access_value} (bitvector 64)));\t {access_str if access_str in MALCOS_CONF.OPaccess_map else 'ERROR'}"


            xstate_name = self.get_xstate_name(rid, xid)
            header = len('(define {0} (list '.format(xstate_name))
            indentation = ''
            for _ in range (0, header):
                indentation += ' '

            operands = optype(xid, instrs, xstate, MALCOS_CONF.register_map)

            regs = ''
            regs += '(vector-immutable\n'

            for idx, reg in enumerate(xstate.regs):
                reg_idx = MALCOS_CONF.map_reg(idx)
                reg_name = MALCOS_CONF.registers.get(reg_idx)
                if reg_idx == 112 or reg_idx ==41: #or reg_idx == 25: # we don't want flags for now
                    break
                if regs != '':
                    regs += indentation

                regs += f"(REG (bv {reg} (bitvector 64)))\t; Register: {reg_name.upper()}\n"

            def format_operand_dict(operand_dict):
                formatted = []
                formatted.append(indentation + "(OPERAND")
                formatted.append(indentation + operand_dict['type'])
                formatted.append(indentation + operand_dict['access'])
                formatted.append(indentation + operand_dict['value'])
                formatted.append(indentation + operand_dict['post_value'])
                formatted.append(indentation + operand_dict['class'])
                formatted.append(")")

                return "\n".join(formatted)

            formatted_operands = [format_operand_dict(operand_dict) for operand_dict in operands]

            if xstate.pc is not None:
                regs += indentation + f"(REG (bv {str(xstate.pc)} (bitvector 64))))\t; PC\n"
                regs += indentation + f"; Opcode: {instrs[xid].name}\n"
                regs += indentation + f"(vector-immutable \n"
                regs += indentation + f"(OPCODE (bv {opcode} (bitvector 64))))\n"
                regs += indentation + f"; Operands\n"
                regs += indentation + '(vector-immutable'
                for operand in formatted_operands:
                    regs += "\n" + operand
                regs += "\n)))"

                return f"; Instruction: {instrs[xid]}\n(define {xstate_name} (make-run\t ; Registers\n{indentation}{regs}\n\n"
            else:
                # Meaning this is the final state
                regs += indentation + f"(REG (bv {str(xstate.regs[7])} (bitvector 64))))\t; PC (final state)\n"
                regs += indentation + f"; Opcode: Final state \n"
                regs += indentation + f"(vector-immutable)\n"
                regs += indentation + f"; Operands\n"
                regs += indentation + '(vector-immutable'
                for operand in formatted_operands:
                    regs += "\n" + operand
                regs += "\n)))"

                return f"; Instruction: Final state\n(define {xstate_name} (make-run\t ; Registers\n{indentation}{regs}\n\n"

        with open(self.work_dir + "/" + self.filename, "a") as f:
            xstates = ''
            for i, xstate in enumerate(run.archstates):
                i = run.archstates.index(xstate)
                if len(run.mem_instrs) > i:
                    f.write(model(run.id, i, xstate, run.mem_instrs, run.mem_instrs[i].opcode, run))
                else:
                    f.write(model(run.id, i, xstate, run.mem_instrs, None, run))
                if xstates == '':
                    xstates += self.get_xstate_name(run.id, i)
                else:
                    xstates += ' ' + self.get_xstate_name(run.id, i)
            f.write(f"(define {self.get_run_name(run.id)} (list {xstates}))\n\n")


    
    def generate_constraints(self, pairs, runs, counter_examples):
        with open(self.work_dir + "/" + self.filename, "a") as f:
            # depth and index
            f.write(f"(define myexpr (cexpr #:depth {str(self.depth)}))\n\n")

            # contraints
            c_constraints = ''
            p_soft_constraints = ''

            rids = []
            for run in runs:
                rids.append(runs[run].id)

            pex = len(runs) - (counter_examples*2)
            if pex > 0:
                # counter-examples
                counter_samples = [(runs[i], runs[i+1]) for i in range(0, (counter_examples*2), 2)]
                for cex in counter_samples:
                    cex_0 = cex[0]
                    cex_1 = cex[1]
                    c_constraints += f"(assert (diff1 {self.get_run_name(cex_0.id)} {self.get_run_name(cex_1.id)} myexpr idx))\n\t\t"

                # positive-examples
                positive_samples = [(runs[i], runs[i+1]) for i in range((counter_examples*2), len(runs), 2)]
                for posex in positive_samples:
                    pex_0 = posex[0]
                    pex_1 = posex[1]
                    p_soft_constraints += f"(no-diff1 {self.get_run_name(pex_0.id)} {self.get_run_name(pex_1.id)} myexpr idx)\n\t\t"
                p_soft_constraints = f"(list {p_soft_constraints})"

            elif pex == 0:
                counter_samples = [(runs[i], runs[i+1]) for i in range(0, (counter_examples*2), 2)]
                for cex in counter_samples:
                    cex_0 = cex[0]
                    cex_1 = cex[1]
                    c_constraints += f"(assert (diff1 {self.get_run_name(cex_0.id)} {self.get_run_name(cex_1.id)} myexpr idx))\n\t\t"

            else:
                print('Constraints could not be generated')
                return

            # Operand indices and SLIDE ranges must be valid even where no example evaluates them
            # (only for core files that define wf-expr, e.g. not the related-work ones in RW/)
            with open(MALCOS_CONF.core_file) as core:
                core_has_wf = "(define (wf-expr" in core.read()
            if core_has_wf:
                wf_run = self.get_run_name(runs[0].id)
                c_constraints += f"(assert (wf-expr myexpr (vector-length (run-runops (list-ref {wf_run} idx)))))\n\t\t"

            if p_soft_constraints:
                # Number of violated positive examples. Not (count false? ...): Rosette's count
                # turns symbolic terms into a concrete count, so the optimizer ignored them
                block_1 = f"(define p-soft-constraints (apply + (map (lambda (b) (if b 0 1)) \n\t\t{p_soft_constraints})))\n\n"
                # First look for an expression that violates no positive example: if there is one
                # it is optimal (the cost is never below 0), and a plain solve is much cheaper than
                # optimize, which also has to prove optimality. Otherwise, optimize as before.
                block_2 = f"(define sol0 (solve (begin\n\t\t{c_constraints}(assert (= p-soft-constraints 0)))))\n\n"
                block_2 += f"\t(define sol (if (sat? sol0) sol0 (with-limits 3600 #f ; seconds and megabytes limits\n\t(optimize\n\t\t#:minimize (list p-soft-constraints)\n\t\t#:guarantee\n\t\t(begin\n\t\t{c_constraints})\n\t\t))))\n\n"

            else:
                block_1 = ""
                block_2 = f"(define sol (solve (begin {c_constraints})))\n\n"

            block_3 = f'(if (sat? sol)\n\t\t(begin\n\t\t\t(print-forms sol)\n\t\t\t(printf "instruction idx: ~a" idx)\n\t\t\t(newline))\n\t\t(printf "Unsat for idx: ~a, skipping..." idx))'

            f.write(f"(define (optimize-for-idx idx)\n\t{block_1}\n\t{block_2}\n\t{block_3})\n")
            f.write(f"(optimize-for-idx 0)")
    
    ## CONJUNCT EVALUATION:
    # def generate_constraints(self, pairs, runs, counter_examples):
    #     with open(self.work_dir + "/" + self.filename, "a") as f:
    #         # Constraints generation
    #         c_constraints = '' # Hard constraints (asserts)
    #         p_soft_constraints = '' # Soft constraints (no-diff list)

    #         pex = len(runs) - (counter_examples * 2)
    #         if pex >= 0:
    #             # counter-examples 
    #             counter_samples = [(runs[i], runs[i+1]) for i in range(0, (counter_examples * 2), 2)]
    #             for cex in counter_samples:
    #                 c_constraints += f"(assert (diff1 {self.get_run_name(cex[0].id)} {self.get_run_name(cex[1].id)} current-expr idx))\n\t\t\t"

    #             # positive-examples 
    #             positive_samples = [(runs[i], runs[i+1]) for i in range((counter_examples * 2), len(runs), 2)]
    #             for posex in positive_samples:
    #                 p_soft_constraints += f"(no-diff1 {self.get_run_name(posex[0].id)} {self.get_run_name(posex[1].id)} current-expr idx)\n\t\t\t"
    #         else:
    #             print('Constraints could not be generated')
    #             return

    #         # Synthesis block for a single component (returns #t if SAT, #f if UNSAT)
    #         block_component = f"""(define (optimize-for-component component idx)
    #     (define-symbolic* target-opcode (bitvector 64))
    #     (define current-expr (IF (EQ (OPCODE 0) (BS target-opcode)) component))
        
    #     (let* ([current-run (list-ref r0 idx)]
    #             [num-ops (vector-length (run-runops current-run))]
    #             [exists? (cond
    #                         [(OPCODE? component) #t]
    #                         [(OPERAND-VALUE? component) (< (OPERAND-VALUE-bs component) num-ops)]
    #                         [(POST-OPERAND-VALUE? component) (< (POST-OPERAND-VALUE-bs component) num-ops)]
    #                         [else #t])])
    #         (if exists?
    #             (let ()
    #                 (define p-soft-constraints (count false? (list {p_soft_constraints})))
    #                 (define sol (with-limits 3600 #f 
    #                                 (optimize
    #                                 #:minimize (list p-soft-constraints)
    #                                 #:guarantee (begin 
    #                                             (assert (eval-pred (EQ (OPCODE 0) (BS target-opcode)) 
    #                                                                 (list-ref r0 idx) 
    #                                                                 (list-ref r0 (+ idx 1))))
    #                                             {c_constraints} 
    #                                             (void)))))
    #                 (if (sat? sol)
    #                     (let* ([val-opcode (evaluate target-opcode (complete-solution sol (symbolics target-opcode)))]
    #                             [comp-str (match component
    #                                         [(OPCODE n) (format "(OPCODE ~a)" n)]
    #                                         [(OPERAND-VALUE n) (format "(OPERAND-VALUE ~a)" n)]
    #                                         [(POST-OPERAND-VALUE n) (format "(POST-OPERAND-VALUE ~a)" n)]
    #                                         [(REG n) (format "(REG ~a)" n)]
    #                                         [_ (format "~a" component)])])
    #                         (printf "(define myexpr (IF (EQ (OPCODE 0) (BS ~a)) ~a))\\n" val-opcode comp-str)
    #                         (printf "instruction idx: ~a\\n\\n" idx)
    #                         #t)
    #                     #f))
    #             #f)))"""

    #         # Main function: aggregates results and only prints UNSAT if all fail
    #         block_all = """(define (optimize-for-idx idx)
    #     (let* ([r-op (optimize-for-component (OPCODE 0) idx)]
    #         [results-loop (for/list ([i (in-range 3)])
    #                             (let ([res-val (optimize-for-component (OPERAND-VALUE i) idx)]
    #                                 [res-post (optimize-for-component (POST-OPERAND-VALUE i) idx)])
    #                             (or res-val res-post)))])
    #     (unless (or r-op (ormap identity results-loop))
    #         (printf "Unsat for idx: ~a, skipping...\\n" idx))))"""

    #         # Write to file
    #         f.write(f"{block_component}\n\n")
    #         f.write(f"{block_all}\n\n")
    #         f.write("(optimize-for-idx 0)\n")



    def from_pc_to_general(self, expr, idx, work_dir, expr_fname):        
        with open(work_dir + "/" + expr_fname, "r") as file:
            lines = file.readlines()
            s = "\n".join(lines[1:])
            s = s.replace("\n", "")
            pattern = r'\(IF\s+\(.+?\)\s+\(.+?\)\)\s*instruction\s+idx:\s*\d+'
            matches = re.findall(pattern, s, re.DOTALL)
            for match in matches:
                parts = match.split('instruction idx: ')
                s = parts[0][:-1]
                id = parts[1].strip()

                if expr == s and id == idx:
                    # Extract the pattern from the fileexpr_filename (assuming it's in the format 'expr-(pattern).txt')
                    pattern = expr_fname.split('expr-')[1].split('.txt')[0]

                    # Construct the corresponding theory file name
                    racket_filename = f"theory-{pattern}.rkt"

                    # Create the full path for the racket file in the same directory
                    racket_file = os.path.join(work_dir, racket_filename)

                    if os.path.exists(racket_file):
                        new_expr = self.expr_modifier(idx, racket_file, expr)
                        if new_expr:
                            return new_expr
                        else:
                            print("The expression couldn't be generalized")
                            return expr
                    break

        print("The expression couldn't be generalized")
        return expr


    def expr_modifier(self, idx, racket_file, e):
        # Parse the input string using nested parentheses
        parsed = nestedExpr('(', ')').parseString(e).asList()

        # Extract the predicate and observation from the parsed result
        if parsed and parsed[0][0] == 'IF':
            pred_list = parsed[0][1]
            obs_list = parsed[0][2]

            def format_expr(expr):
                if isinstance(expr, list):
                    return '(' + ' '.join(format_expr(e) for e in expr) + ')'
                else:
                    return expr

            pred = format_expr(pred_list)
            obs = format_expr(obs_list)

        run = f'r0_{idx}'
        run_info = self.get_run_info(run, racket_file)

        if run_info is None:
            new_e = f'(IF (AND (BOOL #t) {pred}) {obs})'
            return new_e

        opcode, operand_types, operand_access = self.get_operands_info(run_info)

        if not opcode:
            new_e = f'(IF (AND (BOOL #t) {pred}) {obs})'
            return new_e

        sub_expr = self.create_sub_expr(opcode, operand_types, operand_access)

        expression = ''
        expression = f"{sub_expr[-1]}"
        for elem in reversed(sub_expr[:-1]):
            expression = f"(AND {elem} {expression})"

        # Replace expression
        if expression:
            new_e = f'(IF (AND {expression} {pred}) {obs})'
        else:
            new_e = f'(IF (AND (BOOL #t) {pred}) {obs})'
            return new_e

        # print(f'New expression:\n{new_e}')
        return new_e

    def create_sub_expr(self, opcode, operand_types, operand_accesses):
        if opcode:
            opcode_hex = hex(int(opcode))[2:]  # Convert to hex and remove '0x'
            opcode_hex = opcode_hex.zfill(16)  # Fill with leading zeros to get 16 digits

        # Step 2: Create the sub-expression for the opcode
        sub_expr_1 = f"(EQ (OPCODE 0) (BS (bv #x{opcode_hex} 64)))"

        # Step 3: Create the sub-expressions for operand types and operand accesses
        sub_expr_operands = []
        for i, (op_type, op_access) in enumerate(zip(operand_types, operand_accesses)):
            op_type_hex = hex(int(op_type))[2:].zfill(16)  # Convert operand type to hex
            op_access_hex = hex(int(op_access))[2:].zfill(16)  # Convert operand access to hex

            sub_expr_operand_type = f"(EQ (OPERAND-TYPE {i}) (BS (bv #x{op_type_hex} 64)))"
            sub_expr_operands.append(sub_expr_operand_type)
            if op_access_hex != '0000000000000000':
                sub_expr_operand_access = f"(EQ (OPERAND-ACCESS {i}) (BS (bv #x{op_access_hex} 64)))"
                sub_expr_operands.append(sub_expr_operand_access)
            else:
                print(f"Operand access is 0 for operand {i}")
            
        # Step 4: Return all sub-expressions
        sub_exprs = [sub_expr_1] + sub_expr_operands
        return sub_exprs

    def get_operands_info(self, run_info):
        opcode = None
        operand_types = []
        operand_accesses = []

        # Patterns to extract Opcode, OPERAND-TYPE, and OPERAND-ACCESS
        opcode_pattern = r'\(OPCODE\s+\(bv\s+([0-9]+)\s+\(bitvector\s+64\)\)\)'
        operand_type_pattern = r'\(OPERAND-TYPE\s+\(bv\s+([0-9]+)\s+\(bitvector\s+64\)\)\);'
        operand_access_pattern = r'\(OPERAND-ACCESS\s+\(bv\s+([0-9]+)\s+\(bitvector\s+64\)\)\);'

        # Loop through the instruction block (run_info) to extract relevant data
        for line in run_info:
            # Search for Opcode
            if opcode is None:
                opcode_match = re.search(opcode_pattern, line)
                if opcode_match:
                    opcode = opcode_match.group(1)
                    # print(f"Opcode = {opcode}")

            # Search for OPERAND-TYPE
            operand_type_match = re.search(operand_type_pattern, line)
            if operand_type_match:
                operand_type = operand_type_match.group(1)
                operand_types.append(operand_type)

            # Search for OPERAND-ACCESS
            operand_access_match = re.search(operand_access_pattern, line)
            if operand_access_match:
                operand_access = operand_access_match.group(1)
                operand_accesses.append(operand_access)

        return opcode, operand_types, operand_accesses

    def get_run_info(self, run, racket_file):
        with open(racket_file, 'r') as file:
            lines = file.readlines()

        instruction_block = []
        in_block = False
        capture = False

        for line in lines:
            if run in line and not in_block:
                in_block = True
                capture = True

            if capture and line.strip().startswith('; Instruction:'):
                instruction_block = [line]

            if in_block:
                instruction_block.append(line)

            if in_block and line.strip() == ')))':
                break

        return instruction_block if instruction_block else None
