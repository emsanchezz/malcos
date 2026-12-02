"""
File: LOGGER classes
"""

from datetime import datetime
import os
import logging

# ==================================================================================================
# Separate logger class just for timing evaluations
# ==================================================================================================
class ExecutionTimer:
    def __init__(self, log_file):
        self.log_file = log_file
        self.logger = logging.getLogger(__name__)
        if not self.logger.handlers:
            handler = logging.FileHandler(os.path.basename(self.log_file))
            self.logger.addHandler(handler)
            self.logger.setLevel(logging.INFO)

    def measure_execution_time(self, function):
        def wrapper(*args, **kwargs):
            start_time = datetime.now()
            result = function(*args, **kwargs)
            end_time = datetime.now()
            execution_time = end_time - start_time
            self.logger.info(f'Execution time for {function.__name__}: {execution_time.total_seconds()} seconds')
            return result
        return wrapper
    
    class Timer:
        def __init__(self, name, exe_timer):
            self.name = name
            self.logger = exe_timer.logger

        def __enter__(self):
            self.start_time = datetime.now()

        def __exit__(self, type, value, traceback):
            end_time = datetime.now()
            execution_time = end_time - self.start_time
            self.logger.info(f'Execution time for {self.name}: {execution_time.total_seconds()} seconds')