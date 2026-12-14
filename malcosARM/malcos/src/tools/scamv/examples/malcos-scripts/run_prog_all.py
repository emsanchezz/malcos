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
config_path_def = os.path.join(base_dir, "configs", "config_prog.yaml")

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
    os.makedirs(out_dir, exist_ok=True)

    for run in group["runs"]:
        name = run["name"]
        cmd = run["cmd"]
        logging.info(f"Running command for {name}")
        cmd = cmd.split()
        ret = subprocess.run(cmd)
        if ret.returncode != 0:
            logging.error(f"Command failed: {' '.join(cmd)}")
            continue

        if not os.path.isfile(logs_db_path):
            logging.error(f"logs.db not found after command: {' '.join(cmd)}")
            continue

        dest_path = os.path.join(out_dir, f"{name}.db")
        shutil.move(logs_db_path, dest_path)
        logging.info(f"Moved logs.db to {dest_path}")
        
        zip_path = dest_path + ".zip"
        with zipfile.ZipFile(zip_path, 'w', zipfile.ZIP_DEFLATED) as zipf:
            zipf.write(dest_path, arcname=os.path.basename(dest_path))
        logging.info(f"Compressed {dest_path} to {zip_path}")

        os.remove(dest_path)
        logging.info(f"Deleted uncompressed DB {dest_path}")
