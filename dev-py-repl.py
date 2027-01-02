"""Swanky extension for the Emacs REPL's virtual Basedpyright document."""

import keyword
import sys
import time
import types

from swanky_python.swank_common import defslimefun, pydict


def identifier(name):
    return type(name) is str and name.isidentifier() and not keyword.iskeyword(name)


def declaration(name, value):
    # Inspect only known types. Never evaluate a user expression or repr(value).
    kind = type(value)
    if kind is types.ModuleType:
        module = vars(value).get("__name__")
        if type(module) is str and all(map(identifier, module.split("."))):
            # "import pkg.child" binds only pkg in the REPL.
            imports = [f"import {module} as {name}"]
            if module == name:
                for attr, child in vars(value).copy().items():
                    if (identifier(attr) and type(child) is types.ModuleType
                            and sys.modules.get(f"{module}.{attr}") is child):
                        imports.append(f"import {module}.{attr}")
            return "\n".join(imports)
    elif kind is types.FunctionType or kind is types.BuiltinFunctionType or kind is type:
        module, original = value.__module__, value.__name__
        if (type(module) is str and module != "__main__"
                and all(map(identifier, module.split("."))) and identifier(original)
                and type(owner := sys.modules.get(module)) is types.ModuleType
                and vars(owner).get(original) is value):
            return f"from {module} import {original} as {name}"
    return f"{name}: __repl_any"


@defslimefun("swank:dev-py-preamble")
def preamble():
    globals_, locals_ = pydict()
    names = globals_.copy()
    if locals_ is not None:
        names.update(locals_)
    lines = ["from typing import Any as __repl_any"]
    lines.extend(declaration(k, v) for k, v in names.items() if identifier(k))
    return "\n".join(lines) + "\n"


@defslimefun("swank:dev-py-time")
def timed_eval(string):
    """Match listener_eval's presentation handling outside the timed region."""
    from swanky_python import swank_repl as repl
    from swanky_python.swank_common import swank_write_string

    start = time.perf_counter()
    result = repl.python_eval(string)
    elapsed = time.perf_counter() - start
    if image := repl.get_result_image(result):
        repl.rpc.write_image(image)
    elif result is not None:
        repl.pp(result)
    if elapsed < 0.001:
        duration = f"{elapsed * 1e6:.1f} µs"
    elif elapsed < 1:
        duration = f"{elapsed * 1e3:.2f} ms"
    else:
        duration = f"{elapsed:.3f} s"
    swank_write_string(f"Elapsed: {duration}\n", None)
