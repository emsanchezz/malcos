#!/usr/bin/env python3
"""
File: Command Line Interface to Malcos
"""
try:
    from malcos.cli import main
except ImportError as orig_import_error:
    print("[ERROR] Unable to import main from malcos.cli.")
    try:
        # Ensure the correct path to sca_fuzzer.src.cli
        from malcos.revizor.cli import main
    except ImportError:
        print(f"[ERROR] Issue during import of revizor.cli: `{orig_import_error}`")
        exit(1)

if __name__ == '__main__':
    exit_code = main()
    exit(exit_code)
