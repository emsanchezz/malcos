from typing import List, Optional, Callable
from .revizor.fuzzer import Fuzzer

class SynthFuzzer(Fuzzer):
    _existing_test_case: str
    _work_dir: str
    _input_paths: List[str]

    def __init__(self,
                 instruction_set_spec: str,
                 work_dir: str,
                 existing_test_case: str = "",
                 input_paths: Optional[List[str]] = None):
        self._adjust_config(existing_test_case)

        self._existing_test_case = existing_test_case
        self._input_paths = input_paths if input_paths is not None else []
        self._work_dir = work_dir