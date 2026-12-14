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
args = parser.parse_args()

subdirs = args.subdirs

script_print_holbarun = os.path.join(embexp_logs_path, "scripts", "print_holbarun.py")



for subdir in subdirs:
    print("="*80)
    logging.info(f"Processing subdirectory: {subdir.rstrip('/').upper()}")
    path = os.path.join(base_dir, "results", subdir)
    if not os.path.isdir(path):
        raise Exception(f"Missing directory: {path}")

    for file in os.listdir(path):
        if file.startswith("contract") and file.endswith(".zip"):
            zip_path = os.path.join(path, file)

            with zipfile.ZipFile(zip_path, 'r') as zip_ref:
                files = zip_ref.namelist()
                assert len(files) == 1
                extracted_file = files[0]
                zip_ref.extract(extracted_file, path)

            extracted_path = os.path.join(path, extracted_file)

            cmd1 = ["python3", script_print_holbarun, "-db", extracted_path]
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
                logging.warning(f"Could not find run name in output of {script_print_holbarun}")
            else:
                cmd2 = ["python3", script_print_holbarun, "-db", extracted_path, "-rn", run_name, "-c", "-t"]
                logging.info(f"Running: {' '.join(cmd2)}")
                ret = subprocess.run(cmd2, cwd=path)

            if os.path.isfile(extracted_path):
                os.remove(extracted_path)

            extracted_path_backups = extracted_path + ".backups"
            if os.path.isdir(extracted_path_backups):
                shutil.rmtree(extracted_path_backups)
