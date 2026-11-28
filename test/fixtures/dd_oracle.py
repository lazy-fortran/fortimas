#!/usr/bin/env python3
"""Independent ElementTree view of an IDSDef.xml: one line per node.

    dd_oracle.py IDSDEF DUMP   compares DUMP (written by test_dd_release) with the XML.
"""

import sys
import xml.etree.ElementTree as ET

NORMALIZE = {"int_type": "INT_0D", "flt_type": "FLT_0D", "str_type": "STR_0D",
             "cpx_type": "CPX_0D", "flt_1d_type": "FLT_1D", "int_1d_type": "INT_1D",
             "str_1d_type": "STR_1D"}


def lines(path):
    root = ET.parse(path).getroot()
    out = [f"version {root.findtext('version').strip()} cocos {root.findtext('cocos').strip()}"]
    for ids in root.iter("IDS"):
        out.append(f"IDS {ids.get('name')}")

        def walk(node, parent_units):
            for f in node.findall("field"):
                units = f.get("units", "")
                if units == "as_parent":  # resolved as in IMAS-Python's IDSMetadata
                    units = parent_units
                t = f.get("data_type")
                t = NORMALIZE.get(t.lower(), t)
                coords = " ".join(f.get(f"coordinate{k}", "") for k in range(1, 7)).rstrip()
                out.append(f"{ids.get('name')}/{f.get('path')} {t} [{units}] "
                           f"[{coords}] [{f.get('cocos_label_transformation', '')}] "
                           f"[{f.get('change_nbc_previous_name', '')}]")
                walk(f, units)

        walk(ids, "")
    return out


expected = lines(sys.argv[1])
received = open(sys.argv[2], encoding="utf-8").read().splitlines()
if received != expected:
    for i, (a, b) in enumerate(zip(received, expected)):
        if a != b:
            raise SystemExit(f"line {i}: fortimas {a!r} ElementTree {b!r}")
    raise SystemExit(f"{len(received)} lines from fortimas, {len(expected)} from ElementTree")
