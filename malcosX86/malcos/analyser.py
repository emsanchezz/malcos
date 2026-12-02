from .revizor.analyser import Analyser
from .revizor.traces import HTrace, CTrace, Violation, TraceBundle, ContractEqClass, HardwareEqClass

from typing import List


def is_ignored_measurement(htrace) -> bool:
    """ An empty hardware trace (HTrace) is an ignored or corrupted measurement. The contract
    executor returns contract traces (CTrace) instead, which are empty when the target contract
    observes nothing: that is a valid measurement """
    return isinstance(htrace, HTrace) and htrace.is_empty()


class MalcosAnalyser(Analyser):
    def filter_violations(self, ctraces, htraces, test_case_code, inputs, stats_ = False):
        # Skip if there are no htraces
        if not htraces:
            return []

        # Package all the measurements into TraceBundles
        # and filter out the measurements with corrupted/ignored htraces
        measurements = []
        for i, htrace in enumerate(htraces):
            if is_ignored_measurement(htrace):
                continue
            measurements.append(TraceBundle(i, inputs[i], ctraces[i], htrace))
        if not measurements:
            return []
        
        # Build a list of equivalence classes:
        all_classes = ContractEqClass.build_contract_classes(measurements)

        # Filter out ineffective equivalence classes
        effective_classes = [eq_cls for eq_cls in all_classes if len(eq_cls.measurements) >= 2]

        # Sort the classes by ctrace
        effective_classes.sort(key=lambda x: x.ctrace)
        
        # Compute hardware equivalence classes
        for eq_cls in effective_classes:
            hw_classes = HardwareEqClass.build_hw_classes(
                eq_cls.measurements, equivalence_function=self.htraces_are_equivalent)
            eq_cls.set_hw_classes(hw_classes)
        
        # Check if any of the equivalence classes is a contract counterexample
        violations: List[Violation] = []
        for eq_cls in effective_classes:
            hw_classes = eq_cls.get_hw_classes()
            if len(hw_classes) >= 2:
                v = Violation.from_contract_eq_class(eq_cls, inputs, test_case_code)
                violations.append(v)
        return violations    
    
    def htraces_are_equivalent(self, htrace1: HTrace, htrace2: HTrace) -> bool:
        """ Compare two hardware traces according to the current analyser's rules.

        :param htrace1: first hardware trace
        :param htrace2: second hardware trace
        :return: True if the traces are equivalent, False otherwise
        """
        return htrace1 == htrace2