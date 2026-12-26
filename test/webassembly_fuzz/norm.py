#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Normalizes the floats of the input (1.0e10, 10000000000.0, 1e10) to the
repr of Python, and -0.0 to 0.0."""

import re
import sys

num = re.compile(r"-?\d+\.\d+(?:e-?\d+)?|-?\d+(?:\.\d+)?e-?\d+")
for line in sys.stdin:
    sys.stdout.write(
        num.sub(
            lambda m: repr(
                abs(float(m.group())) if float(m.group()) == 0 else float(m.group())
            ),
            line,
        )
    )
