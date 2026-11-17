#!/usr/bin/env python3
from pathlib import Path

config = Path(__file__).resolve().parent.parent / ".demo/data/config.txt"
lines = config.read_text().splitlines()
result = []
for line in lines:
    fields = line.split("|")
    if len(fields) == 11 and fields[0] == "RULE":
        fields[8] = "0"
        line = "|".join(fields)
    result.append(line)
temp = config.with_suffix(".tmp")
temp.write_text("\n".join(result) + "\n")
temp.replace(config)
print("Срок новых записей карантина: 0 дней. Запустите программу заново и выполните новый перенос.")
