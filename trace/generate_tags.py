"""Usage: generate_tags.py hpp|ml|mli tags.json. A name's number is its position in its list."""

import json
import sys

# Key in tags.json -> C++ enum, OCaml type, OCaml conversion from a number.
KINDS = {
    "tag": ("Tag", "t", "of_int"),
    "operation": ("Operation", "operation", "operation_of_int"),
}


def read(path):
    with open(path) as file:
        names = json.load(file)

    if set(names) != set(KINDS):
        sys.exit(f"{path}: expected the keys {', '.join(KINDS)}")

    for kind, listed in names.items():
        if len(set(listed)) != len(listed) or not all(name.isidentifier() for name in listed):
            sys.exit(f"{path}: {kind} needs distinct identifiers")

    return names


def hpp(names):
    enums = []
    for kind, (enum, _, _) in KINDS.items():
        values = "".join(f"\t{name},\n" for name in names[kind])
        enums.append(f"enum class {enum} : uint8_t {{\n{values}}};\n")

    return "#pragma once\n\n#include <cstdint>\n\nnamespace xt::trace {\n\n" + "\n".join(enums) + "\n} // namespace xt::trace\n"


def variant(names, kind):
    _, type_name, _ = KINDS[kind]
    return f"type {type_name} =\n" + "".join(f"  | {name}\n" for name in names[kind])


def ml(names):
    parts = [variant(names, kind) for kind in KINDS]
    for kind, (_, _, function) in KINDS.items():
        cases = "".join(f"  | {number} -> Some {name}\n" for number, name in enumerate(names[kind]))
        parts.append(f"let {function} = function\n{cases}  | _ -> None\n;;\n")

    return "\n".join(parts)


def mli(names):
    parts = [variant(names, kind) for kind in KINDS]
    parts.append("".join(f"val {function} : int -> {type_name} option\n" for _, type_name, function in KINDS.values()))
    return "\n".join(parts)


def main():
    outputs = {"hpp": hpp, "ml": ml, "mli": mli}
    if len(sys.argv) != 3 or sys.argv[1] not in outputs:
        sys.exit(__doc__)

    sys.stdout.write(outputs[sys.argv[1]](read(sys.argv[2])))


if __name__ == "__main__":
    main()
