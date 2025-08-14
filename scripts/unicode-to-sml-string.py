#!/usr/bin/env python3

import sys

first = True
for line in sys.stdin:
    data, _, comment = line.partition('#')
    if not data.strip():
        continue

    code, _, property = data.partition(";")

    codepoints = [chr(int(c, base=16)) for c in code.strip().split()]

    string = "".join(codepoints)

    ml_string = []
    for byte in string.encode('utf-8'):
        ml_string.append(f"\\u00{byte:02x}")

    ml_string = "".join(ml_string)

    match property.strip():
        case "fully-qualified":
            width = "SOME 2"
        case "minimally-qualified":
            width = "SOME 2"
        case "component":
            width = "SOME 2"
        case "unqualified":
            width = "NONE"
        case _:
            raise Exception(property)

    if first:
        print(f"    [ (\"{ml_string}\", {width}, \"{comment.strip()}\") ")
        first = False
    else:
        print(f"    , (\"{ml_string}\", {width}, \"{comment.strip()}\") ")




