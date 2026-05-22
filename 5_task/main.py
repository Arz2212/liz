"""
main.py — Python-интерфейс к Prolog-решателю задачи поиска
минимального остовного дерева (алгоритм Краскала, вариант 13).

Вызывает SWI-Prolog через subprocess.
"""
from __future__ import annotations

import re
import subprocess
import sys
from typing import Mapping as Map

PROLOG_FILE = "mst.pl"


def _parse_edges(raw: str) -> list[tuple]:
    """
    Парсит Prolog-вывод вида:
      [edge(a,b,1),edge(b,c,2)]
    Возвращает список кортежей (u, v, w).
    """
    result = []
    for m in re.finditer(r"edge\((\w+?),(\w+?),(\d+?)\)", raw):
        u, v, w = m.groups()
        result.append((u, v, int(w)))
    return result


def _parse_weight(raw: str) -> int:
    """Извлекает итоговый вес из вывода Prolog (после TW=)."""
    m = re.search(r"TW=(\d+)", raw)
    return int(m.group(1)) if m else 0


def find_mst(edges: list[tuple]) -> tuple[list[tuple], int]:
    """
    Вызывает Prolog-программу mst.pl для поиска минимального
    остовного дерева.

    Параметры
    ---------
    edges : list[tuple]
        Список рёбер в формате [(from, to, weight), ...].
        Вершины могут быть атомами (a, b) или целыми числами.

    Возвращает
    ----------
    (mst_edges, total_weight)
    mst_edges — список рёбер дерева [(from, to, weight), ...]
    total_weight — суммарный вес дерева.
    """
    # Формируем список рёбер в формате Prolog
    edge_terms = ", ".join(
        f"edge({u},{v},{w})" for (u, v, w) in edges
    )
    query = (
        f"Edges = [{edge_terms}], "
        f"mst(Edges, Mst, TW), "
        f"write('MST='), write(Mst), write(' TW='), writeln(TW), "
        f"halt"
    )

    args = [
        "swipl",
        "-s", PROLOG_FILE,
        "-g", query,
        "-t", "halt",
    ]
    try:
        result = subprocess.run(
            args,
            capture_output=True,
            text=True,
            timeout=30,
            cwd=__import__("os").path.dirname(__import__("os").path.abspath(__file__)),
        )
    except FileNotFoundError:
        print("Ошибка: SWI-Prolog (swipl) не найден в PATH", file=sys.stderr)
        sys.exit(1)
    except subprocess.TimeoutExpired:
        print("Ошибка: превышено время ожидания Prolog", file=sys.stderr)
        sys.exit(1)

    stdout = result.stdout
    if result.returncode != 0 or not stdout.strip():
        print(
            f"Ошибка Prolog (код {result.returncode}):\n"
            f"stdout: {stdout}\nstderr: {result.stderr}",
            file=sys.stderr,
        )
        sys.exit(1)

    mst_edges = _parse_edges(stdout)
    total_weight = _parse_weight(stdout)
    return mst_edges, total_weight


def _graph_from_dict(d: Map[str, Map[str, int]]) -> list[tuple]:
    """Вспомогательная функция: словарь смежности → список рёбер."""
    edges = []
    seen = set()
    for u, neighbors in d.items():
        for v, w in neighbors.items():
            if (v, u) not in seen:
                edges.append((u, v, w))
                seen.add((u, v))
    return edges


def _draw_graph(edges: list[tuple], highlight: list[tuple] | None = None) -> None:
    """Простая текстовая визуализация графа и MST."""
    if highlight is None:
        highlight_set = set()
    else:
        highlight_set = {(min(u, v), max(u, v)) for (u, v, _) in highlight}

    all_vertices = sorted(
        set(v for (u, v, _) in edges) | set(u for (u, _, _) in edges),
        key=lambda x: (isinstance(x, str), x),
    )
    print("Вершины:", ", ".join(str(v) for v in all_vertices))
    print("Рёбра (жирным — MST):")
    for (u, v, w) in edges:
        marker = " **MST**" if (min(u, v), max(u, v)) in highlight_set else ""
        print(f"  {u} — {v} : {w}{marker}")


def main() -> None:
    """Демонстрация работы."""
    # Тестовый граф из варианта 13
    test_edges = [
        ("a", "b", 4),
        ("a", "c", 3),
        ("b", "c", 1),
        ("b", "d", 2),
        ("c", "d", 5),
    ]

    print("=" * 50)
    print("Поиск минимального остовного дерева (алгоритм Краскала)")
    print("=" * 50)

    print("\nИсходный граф:")
    _draw_graph(test_edges)

    mst_edges, total = find_mst(test_edges)

    print(f"\nМинимальное остовное дерево (вес = {total}):")
    _draw_graph(test_edges, highlight=mst_edges)


if __name__ == "__main__":
    main()
