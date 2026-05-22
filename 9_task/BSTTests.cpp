// ============================================================================
// BSTTests.cpp — Тесты для C++ реализации BST (Работа 9, Часть 2)
//
// Тесты следуют структуре Tests.hs из работы 8:
//   - Базовые операции: пустое дерево, вставка, дубликаты, удаление
//   - min/max, высота, обходы
//   - fromList/toList, большой набор данных, удаление всех
//   - Контекст проекта (сообщения)
// ============================================================================

#include "BST.h"
#include <iostream>
#include <cassert>
#include <string>
#include <vector>
#include <sstream>

// ── Простой фреймворк тестирования ─────────────────────────────────────────

static int passed = 0;
static int failed = 0;

// ── Вспомогательные функции ───────────────────────────────────────────────

template <typename T>
std::string vecToString(const std::vector<T>& v) {
    std::ostringstream oss;
    oss << "[";
    for (size_t i = 0; i < v.size(); ++i) {
        if (i > 0) oss << " ";
        oss << v[i];
    }
    oss << "]";
    return oss.str();
}

void test(const std::string& name, bool condition, const std::string& failMsg = "") {
    if (condition) {
        std::cout << "  [PASS] " << name << std::endl;
        passed++;
    } else {
        std::cout << "  [FAIL] " << name;
        if (!failMsg.empty())
            std::cout << "\n          Причина: " << failMsg;
        std::cout << std::endl;
        failed++;
    }
}

template <typename T>
void testEqual(const std::string& name, const T& expected, const T& actual) {
    if (expected == actual) {
        std::cout << "  [PASS] " << name << std::endl;
        passed++;
    } else {
        std::cout << "  [FAIL] " << name << std::endl;
        failed++;
    }
}

// Специализация для std::vector<int> — сравнение значений
void testEqual(const std::string& name, const std::vector<int>& expected, const std::vector<int>& actual) {
    if (expected == actual) {
        std::cout << "  [PASS] " << name << std::endl;
        passed++;
    } else {
        std::cout << "  [FAIL] " << name
                  << "\n          ожидалось: " << vecToString(expected)
                  << "\n          получено:   " << vecToString(actual) << std::endl;
        failed++;
    }
}

void printGroup(const std::string& title) {
    std::cout << "\n--- " << title << " ---" << std::endl;
}

// ── Структура-сообщение для контекста проекта ─────────────────────────────

struct MockMessage {
    int time;           // время регистрации (ключ BST)
    std::string sender;
    std::string receiver;
    int length;
    std::string protocol;

    MockMessage() : time(0), length(0) {}
    MockMessage(int t, const std::string& s, const std::string& r,
                int len, const std::string& proto)
        : time(t), sender(s), receiver(r), length(len), protocol(proto) {}

    bool operator<(const MockMessage& other) const { return time < other.time; }
    bool operator==(const MockMessage& other) const { return time == other.time; }
};

// ============================================================================
// Тесты
// ============================================================================

void testEmpty() {
    printGroup("1. Пустое дерево");
    BST<int> t;
    test("Пустое дерево — isEmpty", t.isEmpty());
    testEqual("Размер пустого дерева", 0, t.size());
    testEqual("Высота пустого дерева", 0, t.height());
    test("Поиск в пустом дереве возвращает false", !t.search(5));
    testEqual("toVector пустого дерева", std::vector<int>{}, t.toVector());
}

void testInsert() {
    printGroup("2. Вставка элементов");
    BST<int> t;
    t.insert(10);
    t.insert(5);
    t.insert(15);
    t.insert(3);
    t.insert(7);
    t.insert(12);
    t.insert(18);

    test("Вставка 10 — не пусто", !t.isEmpty());
    testEqual("Поиск 10 после вставки", true, t.search(10));
    testEqual("Размер после 7 вставок", 7, t.size());
    test("Поиск существующего 5", t.search(5));
    test("Поиск существующего 12", t.search(12));
    test("Поиск несуществующего 99", !t.search(99));
    test("Поиск существующего 18", t.search(18));

    std::vector<int> expected = {3, 5, 7, 10, 12, 15, 18};
    testEqual("Обход inOrder (отсортированный)", vecToString(expected), vecToString(t.inOrder()));
}

void testDuplicates() {
    printGroup("3. Обработка дубликатов");
    BST<int> t;
    t.insert(10);
    t.insert(10);
    t.insert(10);
    testEqual("Трижды вставлен дубликат — размер = 1", 1, t.size());
    test("Дубликат присутствует в дереве", t.search(10));
}

void testDelete() {
    printGroup("4. Удаление элементов");
    BST<int> t;
    for (int x : {10, 5, 15, 3, 7, 12, 18}) t.insert(x);

    BST<int> t1 = t; t1.remove(3);   // лист
    testEqual("Размер после удаления листа (3)", 6, t1.size());
    test("Удалённый лист не найден", !t1.search(3));

    BST<int> t2 = t; t2.remove(7);   // узел с одним потомком
    testEqual("Размер после удаления 7", 6, t2.size());

    BST<int> t3 = t; t3.remove(5);   // узел с двумя потомками
    testEqual("Размер после удаления 5", 6, t3.size());
    test("После удаления 5 — оставшиеся есть", t3.search(10) && t3.search(3) && t3.search(7));

    BST<int> t4 = t; t4.remove(10);  // корень
    testEqual("Размер после удаления корня", 6, t4.size());
    test("После удаления корня 10 — не найден", !t4.search(10));

    BST<int> t5 = t; t5.remove(99);  // несуществующий
    testEqual("Удаление несуществующего — размер не изменился", 7, t5.size());
    testEqual("inOrder после неудачного удаления", t.inOrder(), t5.inOrder());
}

void testMinMax() {
    printGroup("5. Минимум и максимум");
    BST<int> t;
    for (int x : {10, 5, 15, 3, 7, 12, 18}) t.insert(x);
    BST<int> e;

    test("Минимум дерева", t.minimum() && *t.minimum() == 3);
    test("Максимум дерева", t.maximum() && *t.maximum() == 18);
    test("Минимум пустого дерева", e.minimum() == nullptr);
    test("Максимум пустого дерева", e.maximum() == nullptr);
}

void testHeight() {
    printGroup("6. Высота дерева");
    BST<int> degenerate;
    for (int i = 1; i <= 5; ++i) degenerate.insert(i);
    // Вырожденное (1→2→3→4→5): высота = 5
    testEqual("Высота вырожденного дерева", 5, degenerate.height());

    BST<int> balanced;
    int keys[] = {3, 1, 5, 2, 4};
    for (int k : keys) balanced.insert(k);
    test("Высота сбалансированного дерева < 5", balanced.height() < 5);

    BST<int> e;
    testEqual("Высота пустого дерева", 0, e.height());

    BST<int> single; single.insert(1);
    testEqual("Высота одного узла", 1, single.height());
}

void testTraversals() {
    printGroup("7. Обходы дерева");
    BST<int> t;
    for (int x : {4, 2, 6, 1, 3, 5, 7}) t.insert(x);

    testEqual("inOrder",  std::vector<int>{1,2,3,4,5,6,7}, t.inOrder());
    testEqual("preOrder", std::vector<int>{4,2,1,3,6,5,7}, t.preOrder());
    testEqual("postOrder",std::vector<int>{1,3,2,5,7,6,4}, t.postOrder());
}

void testFromList() {
    printGroup("8. fromVector / toVector");
    BST<int> t;
    t.fromVector({5, 3, 8, 1, 4, 7, 9});
    testEqual("fromVector: размер", 7, t.size());
    testEqual("fromVector: inorder", std::vector<int>{1,3,4,5,7,8,9}, t.inOrder());
    test("fromVector: все элементы присутствуют",
         t.search(5) && t.search(3) && t.search(8) &&
         t.search(1) && t.search(4) && t.search(7) && t.search(9));
}

void testLargeDataset() {
    printGroup("9. Большой набор данных (1000)");
    BST<int> t;
    for (int i = 1; i <= 1000; ++i) t.insert(i);
    testEqual("1000 элементов: размер", 1000, t.size());
    test("1000 элементов: поиск 500", t.search(500));
    test("1000 элементов: поиск 1", t.search(1));
    test("1000 элементов: поиск 1000", t.search(1000));
    test("1000 элементов: поиск 1001", !t.search(1001));

    std::vector<int> expected(1000);
    for (int i = 0; i < 1000; ++i) expected[i] = i + 1;
    testEqual("1000 элементов: inorder", expected, t.inOrder());
}

void testDeleteAll() {
    printGroup("10. Удаление всех элементов");
    BST<int> t;
    for (int x : {5, 3, 8, 1, 4, 7, 9, 2, 6}) t.insert(x);
    for (int x : {5, 3, 8, 1, 4, 7, 9, 2, 6}) t.remove(x);
    test("Удаление всех — дерево пусто", t.isEmpty());
    testEqual("Удаление всех — размер 0", 0, t.size());
}

void testCopyAndMove() {
    printGroup("11. Копирование и перемещение");
    BST<int> t1;
    for (int i = 1; i <= 5; ++i) t1.insert(i);

    BST<int> t2 = t1;  // копирование
    testEqual("Копия: размер", t1.size(), t2.size());
    testEqual("Копия: inorder совпадает", t1.inOrder(), t2.inOrder());

    BST<int> t3 = std::move(t1);
    testEqual("Перемещение: размер", 5, t3.size());
    test("Перемещение: исходный пуст", t1.isEmpty());

    // Присваивание
    BST<int> t4;
    t4 = t2;
    testEqual("operator=: размер", t2.size(), t4.size());
}

void testProjectContext() {
    printGroup("12. Контекст проекта (сетевые сообщения)");
    BST<MockMessage> t;
    MockMessage msg1(100, "192.168.1.1", "192.168.1.2", 200, "TCP");
    MockMessage msg2(101, "192.168.1.1", "192.168.1.3", 150, "UDP");
    MockMessage msg3(102, "192.168.1.1", "192.168.1.4", 100, "HTTP");
    MockMessage msg4(104, "10.0.0.1",    "255.255.255.255", 300, "UDP");
    MockMessage msg5(105, "172.16.0.1",  "224.0.0.1", 400, "IGMP");

    t.insert(msg1); t.insert(msg2); t.insert(msg3);
    t.insert(msg4); t.insert(msg5);

    testEqual("Размер после 5 вставок", 5, t.size());
    test("Поиск msg1", t.search(msg1));
    test("Поиск msg5", t.search(msg5));
    test("Несуществующее сообщение", !t.search(MockMessage(999, "", "", 0, "")));

    auto vec = t.inOrder();
    testEqual("Порядок сообщений (по времени): размер", (size_t)5, vec.size());
    test("msg1.time == 100", vec[0].time == 100);
    test("msg5.time == 105", vec[4].time == 105);
}

// ============================================================================
// main
// ============================================================================

int main() {
    std::cout << "\n=====================================================" << std::endl;
    std::cout << "  Тесты: BST C++  — Работа 9, Часть 2" << std::endl;
    std::cout << "  Вариант 2: Бинарное дерево поиска" << std::endl;
    std::cout << "=====================================================" << std::endl;

    testEmpty();
    testInsert();
    testDuplicates();
    testDelete();
    testMinMax();
    testHeight();
    testTraversals();
    testFromList();
    testLargeDataset();
    testDeleteAll();
    testCopyAndMove();
    testProjectContext();

    std::cout << "\n-----------------------------------------------------" << std::endl;
    std::cout << "Итого: " << (passed + failed) << " тестов, "
              << passed << " пройдено, " << failed << " не пройдено" << std::endl;
    std::cout << "=====================================================\n" << std::endl;

    return failed == 0 ? 0 : 1;
}
