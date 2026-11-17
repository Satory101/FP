#!/usr/bin/env python3
"""Check the packaged console program without Scala/sbt, using temporary files."""
from pathlib import Path
import os
import subprocess
import tempfile
import time

project = Path(__file__).resolve().parent.parent
jar = project / "dist/FP1.jar"
with tempfile.TemporaryDirectory(prefix="fp1-cli-") as directory:
    base = Path(directory)
    work = base / "work"
    for name in ["old.tmp", "download.part", "project/build.sbt", "project/target/result.bin"]:
        path = work / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("demo")
        if name.endswith((".tmp", ".part")):
            stamp = time.time() - 100 * 3600
            os.utime(path, (stamp, stamp))
    data = base / "data"
    choices = [
        "1", "1", "demo", "Demo", str(work), "3", "10", "1", "keep", "0",
        "2", "1", "4", "8", "да", "0",
        "5", "2", "0", "3", "1", "2", "1", "0", "0",
    ]
    result = subprocess.run(["java", "-jar", str(jar), "--data-dir", str(data)],
        input="\n".join(choices) + "\n", text=True, capture_output=True, timeout=30)
    assert result.returncode == 0, result.stderr
    assert "Перемещено: 3" in result.stdout, result.stdout
    assert "Восстановлено: 1" in result.stdout, result.stdout
    assert "Отчёт сохранён:" in result.stdout, result.stdout
    assert "Неверный ввод" not in result.stdout and "Нет доступного пункта" not in result.stdout, result.stdout
    assert (data / "report.txt").exists()
    assert (work / "old.tmp").exists()
    assert not (work / "download.part").exists()
    records = (data / "state.txt").read_text().splitlines()
    assert sum(x.startswith("QUARANTINE|") for x in records) == 2
    print("OK: ввод → меню → точка → сканирование → выбор → карантин → отчёт → восстановление → сохранение")
    restarted = subprocess.run(["java", "-jar", str(jar), "--data-dir", str(data)],
        input="99\n0\n", text=True, capture_output=True, timeout=30)
    assert "Нет доступного пункта '99'" in restarted.stdout
    assert "Карантин" in restarted.stdout and "История" in restarted.stdout
    assert "Сохранено. Выход" in restarted.stdout
    print("OK: повторный запуск, сохранённые разделы, недоступный номер")
    exited = subprocess.run(["bash", str(project / "run.sh"), "--data-dir", str(base / "exit")],
        input="0\n", text=True, capture_output=True, timeout=30)
    assert exited.returncode == 0 and "Сохранено. Выход" in exited.stdout and not exited.stderr, exited
    print("OK: run.sh, явный выход по пункту 0")
