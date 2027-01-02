"""Swanky extension for the Emacs REPL's virtual Basedpyright document."""

import keyword
import math
import re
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
    swank_write_string(f"Elapsed: {duration(elapsed)}\n", None)


def duration(seconds):
    if seconds < 0.001:
        return f"{seconds * 1e6:.1f} µs"
    if seconds < 1:
        return f"{seconds * 1e3:.2f} ms"
    return f"{seconds:.3f} s"


@defslimefun("swank:dev-py-repeat")
def repeat_eval(string, mode, amount):
    """Compile once and time repeated execution without presenting each result."""
    from swanky_python import swank_common as swank

    if mode == "profile_for":
        seconds = float(amount)
        if not math.isfinite(seconds) or seconds <= 0:
            raise ValueError("Duration must be positive and finite")
    elif mode == "time_n":
        count = int(amount)
        if count <= 0:
            raise ValueError("Iterations must be positive")
    else:
        raise ValueError("Unknown timing mode")

    # Resolve SLIME object references and _ just as Swanky's python_eval does.
    namespace, local = pydict()
    namespace["__swank_presentations__"] = swank.presentations
    if not swank.ipython or swank.request.module != swank.ipython.user_module.__name__:
        namespace["_"] = swank.get_last_result()
    string = re.sub(r"#.\(swank:lookup-presented-object-or-lose (\d+).\)",
                    r"__swank_presentations__[\1]", string)
    # Swanky identifies REPL frames by this filename prefix.
    filename = f"<repl source #{len(swank.repl_source)}>"
    swank.repl_source.append(string)
    swank.cache_source(filename, string)
    code = compile(string, filename, "exec")
    clock = time.perf_counter
    with swank.redirect_io():
        start = clock()
        if mode == "profile_for":
            count = 0
            while True:
                exec(code, namespace, local)
                count += 1
                if clock() - start >= seconds:
                    break
        else:
            for _ in range(count):
                exec(code, namespace, local)
        elapsed = clock() - start

    unit = "iteration" if count == 1 else "iterations"
    swank.swank_write_string(
        f"{count:,} {unit} in {duration(elapsed)}\n"
        f"{duration(elapsed / count)} per iteration\n", None)
