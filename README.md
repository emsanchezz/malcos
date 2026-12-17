# MALCOS

**M**icro-**a**rchitectural **L**eakage **Co**ntract **S**ynthesis (MALCOS): a synthesis engine that refines contracts describing microarchitectural leakage using examples.

This repository contains two tools:

| Tool | Target | Built on | Docs |
|---|---|---|---|
| [`malcosX86`](malcosX86/) | x86-64 | [Revizor](https://github.com/microsoft/sca-fuzzer) | [malcosX86/README.md](malcosX86/README.md) |
| [`malcosARM`](malcosARM/) | ARM | [Scam-V](https://github.com/kth-step/HolBA/tree/master/src/tools/scamv) | [malcosARM/README.md](malcosARM/README.md) |

## Paper

[**Automated Template-free Synthesis of Instruction-Centric Leakage Contracts for Black-Box CPUs**](https://arxiv.org/abs/2607.15118)

Elvira Moreno, Tiziano Marinaro, Ryan Williams, Marco Patrignani, Roberto Guanciale, Hamed Nemati, and Marco Guarnieri (2026).

If you use MALCOS in your research, please cite the paper.

```bibtex
@misc{moreno2026malcos,
  title         = {Automated Template-free Synthesis of Instruction-Centric Leakage Contracts for Black-Box {CPUs}},
  author        = {Moreno, Elvira and Marinaro, Tiziano and Williams, Ryan and Patrignani, Marco and Guanciale, Roberto and Nemati, Hamed and Guarnieri, Marco},
  year          = {2026},
  eprint        = {2607.15118},
  archivePrefix = {arXiv},
  primaryClass  = {cs.CR},
  url           = {https://arxiv.org/abs/2607.15118}
}
```
