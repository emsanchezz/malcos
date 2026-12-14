# malcosARM

MALCOS for ARMv8 (AArch64), built on [Scam-V / HolBA](https://github.com/kth-step/HolBA).

## 1. Docker
```bash
git clone https://github.com/emsanchezz/malcos.git
cd malcos
docker build -f malcosARM/malcos/Dockerfile -t malcos .
docker run -it malcos
```
In the container, `malcosARM/malcos` is at `/opt/HolBA-synth`, and it starts in `/opt/HolBA-synth/src/tools/scamv/examples`.
### Scripts
The malcos scripts are in `malcosARM/malcos/src/tools/scamv/examples/malcos-scripts/`

## 2. Example of use:
```bash
./scamv_buildheap.sh -i 100 -t 10 -sz 15 -gen qc -genpar control_rand -om synth --hw_obs_model hw_cache_tag_index -obs_synth -synth_cex 10 -synth_w_pex 20 -synth_eval 50 -synth_d 1 -synth_gt mem_address_pc -frs -com_synth -com_synth_eval 100
```
