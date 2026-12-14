import os
import zipfile
import subprocess
import logging
import shutil
import yaml
import argparse

logging.basicConfig(level=logging.INFO)

embexp_logs_var = "HOLBA_EMBEXP_LOGS"
if embexp_logs_var in os.environ:
    embexp_logs_path = os.environ[embexp_logs_var]
else:
    raise Exception(f"Environment variable {embexp_logs_var} is not set")

base_dir = os.path.dirname(os.path.abspath(__file__))

logs_db_path = os.path.join(embexp_logs_path, "data", "logs.db")
config_path_def = os.path.join(base_dir, "configs", "config_arch.yaml")

command_get_run = os.path.join(embexp_logs_path, "scripts", "print_holbarun.py")

parser = argparse.ArgumentParser()
parser.add_argument("--config", default=config_path_def)
args = parser.parse_args()
config_path = args.config

with open(config_path) as f:
    cfg = yaml.safe_load(f)

commands = cfg.get("commands", [])




for group in commands:
    subdir = group["dir"]
    print("-"*80)
    logging.info(f"Processing subdirectory: {subdir.rstrip('/').upper()}")

    out_dir = os.path.join(base_dir, "results", subdir)
    if not os.path.isdir(out_dir):
        raise Exception(f"Missing directory: {out_dir}")

    for run in group["runs"]:
        name = run["name"]
        cmd = run["cmd"]
        zip_path = os.path.join(out_dir, f"{name}.db.zip")
        if not os.path.isfile(zip_path):
            logging.warning(f"No zip file found for {name} in {out_dir}")
            continue

        with zipfile.ZipFile(zip_path, 'r') as zipf:
            files = zipf.namelist()
            assert len(files) == 1, f"Unexpected number of files in {zip_path}: {files}"
            extracted_file = files[0]
            if os.path.splitext(extracted_file)[0] != name:
                raise ValueError(f"Expected {name}, got {extracted_file}")
            extracted_path = zipf.extract(extracted_file, out_dir)

        shutil.move(extracted_path, logs_db_path)
        logging.info(f"Restored {name}.db to logs.db")

        extracted_path_backups = extracted_path + ".backups"
        if os.path.isdir(extracted_path_backups):
            shutil.rmtree(extracted_path_backups)

        result = subprocess.run(
            ["python3", command_get_run],
            capture_output=True,
            text=True
        )
        if result.returncode != 0:
            logging.error(f"Failed to get run for {name}: {result.stderr}")
            continue

        output = result.stdout.splitlines()
        run_name = None
        for i, line in enumerate(output):
            if line.strip() == "Holba Runs:" and i + 1 < len(output):
                run_name = output[i + 1].strip()
                break
        if not run_name:
            logging.warning(f"Could not find run name in output  for {name}")
            continue

        logging.info(f"Using: {run_name}")
        logging.info(f"Running command for {name}")
        cmd = cmd.format(run=run_name).split()
        ret = subprocess.run(cmd)
        if ret.returncode != 0:
            logging.error(f"Command failed for {name}: {' '.join(cmd)}")
            continue

        if not os.path.isfile(logs_db_path):
            logging.error(f"logs.db not found after command: {' '.join(cmd)}")
            continue

        new_name = f"contract-{name}.db"
        dest_path = os.path.join(out_dir, new_name)
        shutil.move(logs_db_path, dest_path)
        logging.info(f"Moved logs.db to {dest_path}")

        zip_path = dest_path + ".zip"
        with zipfile.ZipFile(zip_path, 'w', zipfile.ZIP_DEFLATED) as zipf:
            zipf.write(dest_path, arcname=os.path.basename(dest_path))
        logging.info(f"Compressed {dest_path} to {zip_path}")

        os.remove(dest_path)
        logging.info(f"Deleted uncompressed DB {dest_path}")
