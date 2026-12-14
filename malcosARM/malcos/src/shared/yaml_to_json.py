#!/usr/bin/env python3
import sys
import json

def main():
    if len(sys.argv) != 2:
        sys.stderr.write("usage: yaml_to_json.py <file.yaml>\n")
        sys.exit(1)

    try:
        import yaml
    except ImportError:
        sys.stderr.write("error: PyYAML not installed.\n")
        sys.exit(2)

    try:
        with open(sys.argv[1]) as f:
            data = yaml.safe_load(f)
        json.dump(data, sys.stdout, indent=2)
        print()
    except FileNotFoundError:
        sys.stderr.write(f"error: file not found: {sys.argv[1]}\n")
        sys.exit(1)
    except yaml.YAMLError as e:
        sys.stderr.write(f"error: invalid YAML: {e}\n")
        sys.exit(1)

if __name__ == "__main__":
    main()
