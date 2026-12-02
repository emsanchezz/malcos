# malcosX86
Built on [Revizor](https://github.com/microsoft/sca-fuzzer).

## Installation
The preferred installation method is pip inside a virtual environment. Python 3.11 or later is required.
```bash
# create and activate a virtual environment
sudo apt install python3.11 python3.11-venv
python3.11 -m venv ~/venv-malcos
source ~/venv-malcos/bin/activate
```

### 1. Install Racket/Rosette
Download Racket for your platform from [here](https://racket-lang.org/download/).

The install includes the `raco` package manager, which installs Rosette:
```bash
raco pkg install rosette
```

### 2. Install dependencies
```bash
pip install -r malcosX86/requirements.txt
```
Revizor is vendored in `malcosX86/malcos/revizor`, so it does not need to be installed separately.

### 3. Install the Revizor executor
```bash
# building a kernel module requires kernel headers
sudo apt-get install linux-headers-$(uname -r)
cd malcosX86/malcos/revizor/x86/executor
make && make install   # inside a virtual machine: make VMBUILD=1 && make install
cd -
```
This step needs real x86 hardware. Without it, MALCOS can still run in software with the contract
executor (`"executor": "contract_executor"` plus a `contract_target` in the configuration file).

### 4. Download the ISA spec
Run from the repository root:
```bash
python3 malcosX86/malcos.py download_spec -a x86-64 \
    --extensions BASE SSE SSE2 CLFLUSHOPT CLFSH \
    -o malcosX86/malcos/x86/isa_spec/base.json
```

### 5. Example of use
MALCOS resolves its internal files relative to the repository root, so run it from there:
```bash
python3 malcosX86/malcos.py synth \
    -c malcosX86/examples/cmov.yaml \
    -s malcosX86/malcos/x86/isa_spec/base.json \
    -i 50 -n 1000 -w ./results \
    --generalize --minimize --contract-minimizer
```
