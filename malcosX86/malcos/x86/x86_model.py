from ..model import ParametricTaintTracker


class X86ParametricTaintTracker(ParametricTaintTracker):
    """
    x86-specific parametric taint tracker.
    The constructor (bases, target_desc) and the ISA descriptions (register normalization,
    usable registers) are inherited from UnicornTaintTracker via the X86TargetDesc passed in.
    """
