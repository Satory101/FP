#!/usr/bin/env python3
"""Compile sources, run regression tests and rebuild dist/FP1.jar."""
from pathlib import Path
import subprocess
import zipfile

project = Path(__file__).resolve().parent.parent
subprocess.run(["sbt", "test", "writeRuntimeClasspath"], cwd=project, check=True)
entries = (project / "target/runtime-classpath.txt").read_text().splitlines()
output = project / "dist/FP1.jar"
output.parent.mkdir(exist_ok=True)
seen = set()
with zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as result:
    result.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\r\nMain-Class: cleaner.Main\r\n\r\n")
    seen.add("META-INF/MANIFEST.MF")
    def add(name, content):
        upper = name.upper()
        if name not in seen and not (upper.startswith("META-INF/") and upper.endswith((".SF", ".RSA", ".DSA"))):
            result.writestr(name, content)
            seen.add(name)
    for entry in entries:
        path = Path(entry)
        if path.is_dir():
            for file in sorted(path.rglob("*")):
                if file.is_file():
                    add(file.relative_to(path).as_posix(), file.read_bytes())
        else:
            with zipfile.ZipFile(path) as source:
                for name in source.namelist():
                    if not name.endswith("/"):
                        add(name, source.read(name))
print(output)
