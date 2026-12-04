"""Explicit environment inspection; never start a notebook kernel."""
import importlib.util
import json
import sys


def inspect_environment():
    result = {"executable": sys.executable, "prefix": sys.prefix,
              "modules": {}, "kernels": {}}
    for module in ("ipykernel", "nbclient", "yaml", "jupyter_client"):
        try:
            result["modules"][module] = importlib.util.find_spec(module) is not None
        except (ImportError, ValueError, AttributeError):
            result["modules"][module] = False
    try:
        from jupyter_client.kernelspec import KernelSpecManager
        result["kernels"] = {
            name: {"argv": value["spec"]["argv"],
                   "env": {key: val for key, val in value["spec"].get("env", {}).items()
                           if key in ("PATH", "PYTHONHOME", "PYTHONPATH", "VIRTUAL_ENV")},
                   "resource_dir": value["resource_dir"]}
            for name, value in KernelSpecManager().get_all_specs().items()
        }
    except Exception as error:
        result["kernel_error"] = str(error)
    return result


if __name__ == "__main__":
    print("AWC_DIAGNOSTICS_JSON=" + json.dumps(inspect_environment()))
