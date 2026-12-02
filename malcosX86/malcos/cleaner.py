import re
from collections import defaultdict
from .config import MALCOS_CONF

class Cleaner: 
    def __init__(self, contract):
        self.contract_cand = contract
        
    """
    #  Common functions
    """
    def parse_expression(self, expr):
        tokens = re.findall(r'\(|\)|[a-zA-Z0-9#-]+|#x[0-9a-fA-F]+|[-+]?[0-9]+', expr)
        stack = []
        current = []

        for token in tokens:
            if token == '(':
                stack.append(current)
                current = []
            elif token == ')':
                subexpr = current
                current = stack.pop()
                current.append(subexpr)
            else:
                current.append(token)
        
        return current[0]
    
    def stringify_expression(self, expr):
        if isinstance(expr, list):
            return '(' + ' '.join(self.stringify_expression(e) for e in expr) + ')'
        else:
            return str(expr)
        
    def expression_splitter(self, expression):
        splitted_expression = {}
  
        self.contract_cand = list(set(self.contract_cand))

        expression = expression.strip()
        if not expression.startswith("(IF") or not expression.endswith(")"):
            raise ValueError("Expression must start with '(IF' and end with ')'")
        
        expression = expression[3:].strip()[1:-1].strip()

        # Extract the instruction-dependent part (inside the AND block)
        instruction_dependent, remaining = self.extract_block(expression)
        
        # Extract the data-dependent part
        data_dependent, observation = self.extract_block(remaining)
        
        # data_dependent_long = data_dependent + observation
        
        splitted_expression[expression] = {
            'instruction_dependent': instruction_dependent,
            'data_dependent': data_dependent,
            'observation': observation
        }
        
        return splitted_expression
    
    def extract_block(self, s):
        stack = []
        start_idx = 0
        for i, char in enumerate(s):
            if char == '(':
                if not stack:
                    start_idx = i
                stack.append(char)
            elif char == ')':
                stack.pop()
                if not stack:
                    return s[start_idx:i+1], s[i+1:].strip()  # Return block and remaining string
        return s, ""  # In case there's no block
    
    """
    #  Expression Simplification
    #  Called everytime the Refiner returns a new expression
    """
    def simplify_expression(self, s, idx,  working_directory, refiner, generalize, timestamp, expr_fname):
        
        # attempt to generalize expression:
        if generalize:
            generalized_s = refiner.from_pc_to_general(s, idx, working_directory, expr_fname)
            with open(working_directory + "/" + "cleaner" + timestamp + ".txt", "a") as file:
                file.write('\nidx:' + idx + '\tgeneralized:' + generalized_s + '\n')
        
        # attempt to simplify expression:
        splitted_s = self.expression_splitter(generalized_s)
        
        keys = list(splitted_s.keys())

        expr = keys[0]
        
        data1 = splitted_s[expr]['data_dependent']
        
        data1 = self.process_data_dependent(data1)
        splitted_s[expr]['data_dependent'] = data1
        
        for key, dic in splitted_s.items():
            new_expr = self.build_expr(dic)
        
        return new_expr
              
    def process_data_dependent(self, data1):
        # Simplificar ambas entradas recursivamente
        parsed_data1 = self.parse_expression(data1)
        simplified_data1 = self.simplify_bool_expression(parsed_data1)
        
        return self.stringify_expression(simplified_data1)
    
    def simplify_bool_expression(self, expression):
        # Caso base: simplificar (BOOL #t)
        if expression[0] == 'BOOL':
            return expression
        
        if expression[0] == 'EQ':
            if expression[1] == expression[2]:
                expression = ['BOOL', '#t'] 
                return expression
            else:
                return expression
            
        if expression[0] == 'AND':
            combined = ['AND']
            for subexpr in expression[1:]:
                combined.append(self.simplify_bool_expression(subexpr))

            # (AND #t X) -> X
            if combined[1] == ['BOOL', '#t'] or combined[2] == ['BOOL', '#t']:
                return combined[1] if combined[1] != ['BOOL', '#t'] else combined[2]

            # (AND X X) -> X (not #t: that would make the clause unconditional)
            if combined[1] == combined[2]:
                return combined[1]
            else:
                return combined

        # Return the expression unchanged if no simplification was applied
        return expression
    
    
    """
    #  Expression Unification
    #  Called everytime the Refiner returns a new expression and the contract has more than 1 expression
    """
    def unify_contract(self, contract_candidate):
        splitted_contract = {}
        
        for expression in contract_candidate:
            splitted_expression = self.expression_splitter(expression)
            splitted_contract.update(splitted_expression)
        
        new_splitted_contract = self.compare_data_dependent(splitted_contract)
        
        if new_splitted_contract:
            new_candidate = []
            for key, dic in new_splitted_contract.items():
                new_candidate.append(self.build_expr(dic))
            
            if new_candidate:    
                return new_candidate
            else:
                return contract_candidate
        return contract_candidate
          
    def build_expr(self, d):
        instruction_dependent = d.get('instruction_dependent', '')
        data_dependent = d.get('data_dependent', '')
        observation = d.get('observation', '')
        
        if instruction_dependent:
            return f"(IF (AND {instruction_dependent} {data_dependent}{observation})"
        else:
            return f"(IF {data_dependent}{observation}"

    def normalize_comparison(self, data):
        # Function to flip comparision values
        match = re.search(r'\(EQ\s*\((.*?)\)\s*\((.*?)\)\)', data)
        
        if match:
            part1, part2 = match.groups()
            inverted_eq = f'(EQ ({part2}) ({part1}))'
            data = re.sub(r'\(EQ\s*\((.*?)\)\s*\((.*?)\)\)', inverted_eq, data)
            return data
        
        else:
            return data
        
    def compare_data_dependent(self, splitted_contract):
        keys = list(splitted_contract.keys())
        n = len(keys)

        i = 0
        while i < n:
            j = i + 1
            while j < n:
                expr1 = keys[i]
                expr2 = keys[j]
                
                obs1 = splitted_contract[expr1]['observation']
                obs2 = splitted_contract[expr2]['observation']
                data1 = splitted_contract[expr1]['data_dependent']
                data2 = splitted_contract[expr2]['data_dependent']
                
                normalized_data1 = self.normalize_comparison(data1)
                normalized_data2 = self.normalize_comparison(data2)
                
                if obs1 == obs2:
                    if data1 == data2 or normalized_data1 == data2 or normalized_data2 == data1: #or data1 == '(BOOL #t)' or data2 == '(BOOL #t)':
                        # print(f"The data_dependent_long of expressions '{expr1}' and '{expr2}' are the same.")
                        
                        instr1 = splitted_contract[expr1]['instruction_dependent']
                        instr2 = splitted_contract[expr2]['instruction_dependent']

                        if instr1 == instr2:
                            # splitted_contract[expr1]['instruction_dependent'] = instr1  
                            del splitted_contract[expr2] 
                        else:
                            # Function to unify instruction_dependent part
                            new_instruction_dependent = self.combine_expressions(instr1, instr2)
                            
                            def expr_to_string(new_instruction_dependent):
                                if isinstance(new_instruction_dependent, list):
                                    return f"({' '.join(expr_to_string(e) for e in new_instruction_dependent)})"
                                elif isinstance(new_instruction_dependent, tuple):  # Si encontramos una tupla, la convertimos a cadena
                                    return f"({' '.join(expr_to_string(e) for e in new_instruction_dependent)})"
                                return str(new_instruction_dependent)
                            
                            if new_instruction_dependent:
                                new_instruction_dependent_str = expr_to_string(new_instruction_dependent)
                                
                                splitted_contract[expr1]['instruction_dependent'] = new_instruction_dependent_str
                                del splitted_contract[expr2]
                            
                        
                        keys = list(splitted_contract.keys())
                        n = len(keys)
                        
                        j += 1
                    else:
                        j += 1
                else:
                    j += 1
            i += 1
            
        return splitted_contract

    def extract_terms(self, parsed_expr, term_type):
        terms = defaultdict(list)
        
        def traverse(expr):
            if isinstance(expr, list):
                if len(expr) > 2 and expr[0] == 'EQ' and expr[1][0] == term_type:
                    index = expr[1][1]  # El índice (por ejemplo, '0' o '1')
                    terms[index].append(expr)
                else:
                    for sub_expr in expr:
                        traverse(sub_expr)
        
        traverse(parsed_expr)
        return terms

    def make_tuple(self, thing):
        if isinstance(thing, list):
            return tuple(self.make_tuple(i) for i in thing)
        return thing

    def combine_terms(self, term_type, terms1, terms2):
        combined_terms = defaultdict(set)
    
        for index, term_list in terms1.items():
            for term in term_list:
                key = index  
                value = self.make_tuple(term[2])  
                combined_terms[key].add(tuple(value))  
        
        for index, term_list in terms2.items():
            for term in term_list:
                key = index  
                value = self.make_tuple(term[2]) 
                combined_terms[key].add(tuple(value))
        
        def nest_or_expressions(or_expr):
            if len(or_expr) == 3:
                return or_expr
            # Otherwise, nest the first two values, and recursively nest the rest.
            return ['OR', nest_or_expressions(or_expr[:3]), or_expr[3]]

        combined_exprs = []
        for key, values in combined_terms.items():
            # Build an OR expression
            or_expr = ['OR']
            
            # For each value, create an EQ expression
            for value in values:
                or_expr.append(['EQ', [term_type, key], list(value)])
            
            # Nest the OR expressions if there are more than two EQ conditions
            if len(or_expr) > 3:
                or_expr = nest_or_expressions(or_expr)
            
            combined_exprs.append(or_expr if len(or_expr) > 2 else or_expr[1])
        
        return combined_exprs

    def combine_expressions(self, expr1, expr2):
        parsed_expr1 = self.parse_expression(expr1)
        parsed_expr2 = self.parse_expression(expr2)
        
        opcode_terms1 = self.extract_terms(parsed_expr1, 'OPCODE')
        opcode_terms2 = self.extract_terms(parsed_expr2, 'OPCODE')
        
        operand_type_terms1 = self.extract_terms(parsed_expr1, 'OPERAND-TYPE')
        operand_type_terms2 = self.extract_terms(parsed_expr2, 'OPERAND-TYPE')
        
        operand_access_terms1 = self.extract_terms(parsed_expr1, 'OPERAND-ACCESS')
        operand_access_terms2 = self.extract_terms(parsed_expr2, 'OPERAND-ACCESS')
        
        if len(operand_access_terms1) != len(operand_access_terms2) or len(operand_type_terms1) != len(operand_type_terms2):
            return None
        
        combined_opcodes = self.combine_terms('OPCODE', opcode_terms1, opcode_terms2)
        combined_operand_types = self.combine_terms('OPERAND-TYPE', operand_type_terms1, operand_type_terms2)
        combined_operand_accesses = self.combine_terms('OPERAND-ACCESS', operand_access_terms1, operand_access_terms2)
        
        combined_expr = ['AND']
        big_combo = combined_opcodes + combined_operand_types + combined_operand_accesses
                
        def generate_nested_ands(big_combo):
            nested_expression = big_combo[-1]
        
            for i in range(len(big_combo) - 2, -1, -1):
                nested_expression = ['AND', big_combo[i], nested_expression]
                
            return nested_expression
        
        nested_combo = generate_nested_ands(big_combo)
                    
        return nested_combo

    def combine_expressions(self, expr1, expr2):
        parsed_expr1 = self.parse_expression(expr1)
        parsed_expr2 = self.parse_expression(expr2)
        
        opcode_terms1 = self.extract_terms(parsed_expr1, 'OPCODE')
        opcode_terms2 = self.extract_terms(parsed_expr2, 'OPCODE')
        
        operand_type_terms1 = self.extract_terms(parsed_expr1, 'OPERAND-TYPE')
        operand_type_terms2 = self.extract_terms(parsed_expr2, 'OPERAND-TYPE')
        
        operand_access_terms1 = self.extract_terms(parsed_expr1, 'OPERAND-ACCESS')
        operand_access_terms2 = self.extract_terms(parsed_expr2, 'OPERAND-ACCESS')
        
        if len(operand_access_terms1) != len(operand_access_terms2) or len(operand_type_terms1) != len(operand_type_terms2):
           return None
        
        combined_opcodes = self.combine_terms('OPCODE', opcode_terms1, opcode_terms2)
        combined_operand_types = self.combine_terms('OPERAND-TYPE', operand_type_terms1, operand_type_terms2)
        combined_operand_accesses = self.combine_terms('OPERAND-ACCESS', operand_access_terms1, operand_access_terms2)
        
        combined_expr = ['AND']
        big_combo = combined_opcodes + combined_operand_types + combined_operand_accesses
        # big_combo = combined_opcodes
                
        def generate_nested_ands(big_combo):
            nested_expression = big_combo[-1]
        
            for i in range(len(big_combo) - 2, -1, -1):
                nested_expression = ['AND', big_combo[i], nested_expression]
                
            return nested_expression
        
        nested_combo = generate_nested_ands(big_combo)
                    
        return nested_combo