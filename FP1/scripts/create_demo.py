#!/usr/bin/env python3
from pathlib import Path
import os
import time

base = Path(__file__).resolve().parent.parent / ".demo"
work = base / "work"
if work.exists():
    raise SystemExit(".demo/work уже существует. Для новой демонстрации сначала переименуйте папку .demo.")
files = {
    "old.tmp": "old temporary file\n",
    "recent.tmp": "recent temporary file\n",
    "download.part": "incomplete download\n",
    "keep/old.tmp": "excluded temporary file\n",
    "notes.txt": "normal file\n",
    "project/build.sbt": 'name := "demo"\n',
    "project/target/result.bin": "compiled result\n",
    "project/target/inside.tmp": "nested temporary file\n",
    "unmarked/target/result.bin": "no project marker\n",
}
for name, content in files.items():
    p = work / name
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(content)
    if name.endswith((".tmp", ".part")) and name != "recent.tmp":
        stamp = time.time() - 100 * 3600
        os.utime(p, (stamp, stamp))
(base / "restore").mkdir()
print("Точка поиска:", work.resolve())
print("Каталог восстановления:", (base / "restore").resolve())
