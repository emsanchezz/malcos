import os
import zipfile
import subprocess
import logging
import shutil
import argparse

logging.basicConfig(level=logging.INFO)

embexp_logs_var = "HOLBA_EMBEXP_LOGS"
if embexp_logs_var in os.environ:
    embexp_logs_path = os.environ[embexp_logs_var]
else:
    raise Exception(f"Environment variable {embexp_logs_var} is not set")

base_dir = os.path.dirname(os.path.abspath(__file__))

parser = argparse.ArgumentParser()
parser.add_argument("--subdirs", nargs="+", required=True, help="List of subdirectories to process")
parser.add_argument("--num-progs", type=int, default=0)
parser.add_argument("--extra-args1", nargs=argparse.REMAINDER, default=[], help="Extra flags for args1")
args = parser.parse_args()

subdirs = args.subdirs
num_progs = args.num_progs
extra_args1 = args.extra_args1

script_print_run = os.path.join(embexp_logs_path, "scripts/print_holbarun.py")
script_print_results = os.path.join(embexp_logs_path, "scripts", "print_synth_results.py")
args1 = "-full_stat -stat -t -m -pt -et -d -x -xd -ln HOLBA.{run} -rout -pid_e {n} " + " ".join(extra_args1)
args2 = "-full_stat -stat -t -m -pt -d -x -xd -ln HOLBA.{run} -rout -pid_s {n}"



for subdir in subdirs:
    print("="*80)
    logging.info(f"Processing subdirectory: {subdir.rstrip('/').upper()}")
    path = os.path.join(base_dir, "results", subdir)
    if not os.path.isdir(path):
        raise Exception(f"Missing directory: {path}")

    for file in os.listdir(path):
        if file.endswith(".zip"):
            zip_path = os.path.join(path, file)
            filename = os.path.splitext(file)[0]

            with zipfile.ZipFile(zip_path, 'r') as zip_ref:
                files = zip_ref.namelist()
                assert len(files) == 1
                extracted_file = files[0]
                zip_ref.extract(extracted_file, path)

            extracted_path = os.path.join(path, extracted_file)

            cmd1 = ["python3", script_print_run, "-db", extracted_path]
            logging.info(f"Running: {' '.join(cmd1)}")
            result = subprocess.run(
                cmd1,
                capture_output=True,
                text=True,
                cwd=path
            )

            output = result.stdout.splitlines()
            run_name = None
            for i, line in enumerate(output):
                if line.strip() == "Holba Runs:" and i + 1 < len(output):
                    run_name = output[i + 1].strip()
                    break

            if not run_name:
                logging.warning(f"Could not find run name in output of {' '.join(cmd1)}")
            else:
                if file.startswith("contract"):
                    cmd_args = args2.format(run=run_name, n=(num_progs+1)).split()
                else:
                    cmd_args = args1.format(run=run_name, n=num_progs).split()

                cmd_save_results = ["python3", script_print_results, "-db", extracted_path] + cmd_args
                logging.info(f"Running: {' '.join(cmd_save_results)}")
                ret = subprocess.run(cmd_save_results, capture_output=True, text=True, cwd=path)

                if ret.returncode != 0:
                    logging.error(f"Command failed: {' '.join(cmd_save_results)}")
                else:
                    output_text = ret.stdout
                    output_file = os.path.join(path, f"{filename}.txt")
                    with open(output_file, "w") as f:
                        f.write(output_text)

            if os.path.isfile(extracted_path):
                os.remove(extracted_path)

            extracted_path_backups = extracted_path + ".backups"
            if os.path.isdir(extracted_path_backups):
                shutil.rmtree(extracted_path_backups)

