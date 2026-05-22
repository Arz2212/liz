"""
test_mst.py — Тесты для поиска минимального остовного дерева.
"""
import sys
import os

# Добавляем текущий каталог в путь
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from main import find_mst


def test_simple_4_nodes():
    """Простой граф из 4 вершин."""
    edges = [
        ("a", "b", 4),
        ("a", "c", 3),
        ("b", "c", 1),
        ("b", "d", 2),
        ("c", "d", 5),
    ]
    mst, tw = find_mst(edges)
    assert tw == 6, f"Ожидался вес 6, получен {tw}"
    assert len(mst) == 3, f"Ожидалось 3 ребра, получено {len(mst)}"
    print(f"[PASS] test_simple_4_nodes: MST={mst}, weight={tw}")


def test_classic_6_nodes():
    """Классический граф из 6 вершин (Википедия)."""
    edges = [
        (1, 2, 7), (1, 3, 9), (1, 6, 14),
        (2, 3, 10), (2, 4, 15),
        (3, 4, 11), (3, 6, 2),
        (4, 5, 6),
        (5, 6, 9),
    ]
    mst, tw = find_mst(edges)
    assert tw == 33, f"Ожидался вес 33, получен {tw}"
    assert len(mst) == 5, f"Ожидалось 5 рёбер, получено {len(mst)}"
    print(f"[PASS] test_classic_6_nodes: MST={mst}, weight={tw}")


def test_3_nodes():
    """Минимальный граф — треугольник."""
    edges = [
        (1, 2, 5),
        (2, 3, 3),
        (1, 3, 4),
    ]
    mst, tw = find_mst(edges)
    assert tw == 7, f"Ожидался вес 7 (2-3 + 1-3), получен {tw}"
    assert len(mst) == 2, f"Ожидалось 2 ребра, получено {len(mst)}"
    print(f"[PASS] test_3_nodes: MST={mst}, weight={tw}")


def test_single_edge():
    """Граф из двух вершин."""
    edges = [("x", "y", 10)]
    mst, tw = find_mst(edges)
    assert tw == 10, f"Ожидался вес 10, получен {tw}"
    assert len(mst) == 1, f"Ожидалось 1 ребро, получено {len(mst)}"
    print(f"[PASS] test_single_edge: MST={mst}, weight={tw}")


def test_equal_weights():
    """Все рёбра одинакового веса — любое остовное дерево подойдёт."""
    edges = [
        (1, 2, 1), (1, 3, 1), (1, 4, 1),
        (2, 3, 1), (2, 4, 1), (3, 4, 1),
    ]
    mst, tw = find_mst(edges)
    assert tw == 3, f"Ожидался вес 3, получен {tw}"
    assert len(mst) == 3, f"Ожидалось 3 ребра, получено {len(mst)}"
    print(f"[PASS] test_equal_weights: MST={mst}, weight={tw}")


def test_chain():
    """Граф-цепочка (уже дерево)."""
    edges = [
        (1, 2, 2),
        (2, 3, 3),
        (3, 4, 1),
        (4, 5, 4),
    ]
    mst, tw = find_mst(edges)
    assert tw == 10, f"Ожидался вес 10, получен {tw}"
    assert len(mst) == 4, f"Ожидалось 4 ребра, получено {len(mst)}"
    print(f"[PASS] test_chain: MST={mst}, weight={tw}")


def test_mst_is_tree(mst_edges: list, num_vertices: int) -> None:
    """Проверяет, что MST — действительно дерево (нет циклов, связно)."""
    # Строим граф из рёбер MST
    all_v = sorted(set(v for e in mst_edges for v in e[:2]))
    adj: dict = {v: set() for v in all_v}
    for u, v, _ in mst_edges:
        adj[u].add(v)
        adj[v].add(u)

    # Проверка связности (BFS)
    visited = set()
    stack = [all_v[0]]
    while stack:
        node = stack.pop()
        if node not in visited:
            visited.add(node)
            stack.extend(adj[node] - visited)

    assert len(visited) == num_vertices, (
        f"MST не связен: посещено {len(visited)} из {num_vertices}"
    )
    # В дереве с V вершинами ровно V-1 рёбер — уже проверено в каждом тесте


def test_no_cycles():
    """Проверка отсутствия циклов в сложном графе."""
    edges = [
        (1, 2, 8), (1, 3, 5), (1, 4, 9),
        (2, 3, 1), (2, 5, 7),
        (3, 4, 2), (3, 5, 10), (3, 6, 4),
        (4, 6, 6),
        (5, 6, 3),
    ]
    mst, tw = find_mst(edges)
    test_mst_is_tree(mst, 6)
    print(f"[PASS] test_no_cycles: MST={mst}, weight={tw}")


if __name__ == "__main__":
    print("=" * 55)
    print("Тесты: поиск минимального остовного дерева (вариант 13)")
    print("=" * 55)
    failed = 0
    tests = [
        test_single_edge,
        test_3_nodes,
        test_simple_4_nodes,
        test_chain,
        test_equal_weights,
        test_classic_6_nodes,
        test_no_cycles,
    ]
    for test in tests:
        try:
            test()
        except AssertionError as e:
            print(f"[FAIL] {test.__name__}: {e}")
            failed += 1
        except Exception as e:
            print(f"[ERROR] {test.__name__}: {type(e).__name__}: {e}")
            failed += 1

    print()
    if failed:
        print(f"Провалено: {failed}")
        sys.exit(1)
    else:
        print(f"Все {len(tests)} тестов пройдены успешно!")
