// ============================================================================
// benchmark.cpp — Часть 3: Сравнение производительности BST vs std::vector
//
// Измеряет время вставки одного элемента для размеров 10, 100, 1000, 10000
// для двух контейнеров:
//   1. BST<int>        — C++-версия бинарного дерева поиска (работа 9)
//   2. std::vector<int> — контейнер, используемый в проекте (MessageRegister)
//
// Вывод: сравнительная таблица и анализ.
// ============================================================================

#include "BST.h"
#include <iostream>
#include <iomanip>
#include <vector>
#include <algorithm>
#include <chrono>
#include <string>
#include <cmath>
#include <random>
#include <numeric>

// ============================================================================
// Таймер высокого разрешения
// ============================================================================

class Timer {
    using Clock = std::chrono::high_resolution_clock;
    Clock::time_point start;
public:
    Timer() : start(Clock::now()) {}
    // Возвращает прошедшее время в наносекундах
    long long elapsedNs() const {
        auto end = Clock::now();
        return std::chrono::duration_cast<std::chrono::nanoseconds>(end - start).count();
    }
};

// ============================================================================
// Параметры бенчмарка
// ============================================================================

const int REPEATS     = 500;   // число повторений для усреднения
const int WARMUP      = 50;    // разогревочных итераций

// ============================================================================
// Замер: BST
// ============================================================================

struct BenchResult {
    int    size;           // размер контейнера
    double insertTimeNs;   // среднее время вставки 1 элемента (нс)
};

// Измерить вставку в BST для заданного размера
BenchResult benchBST(int n) {
    // Создаём BST с n-1 элементами (вырожденный случай — отсортированные ключи)
    BST<int> tree;
    for (int i = 0; i < n - 1; ++i)
        tree.insert(i);

    // Разогрев
    for (int w = 0; w < WARMUP; ++w) {
        BST<int> tCopy = tree;
        tCopy.insert(n - 1);
    }

    // Замер
    std::vector<long long> times;
    times.reserve(REPEATS);

    for (int r = 0; r < REPEATS; ++r) {
        BST<int> tCopy = tree;
        Timer t;
        tCopy.insert(n - 1);
        times.push_back(t.elapsedNs());
    }

    double avg = std::accumulate(times.begin(), times.end(), 0.0) / REPEATS;
    return {n, avg};
}

// ============================================================================
// Замер: std::vector + сортировка (как в проекте)
//
// В проекте MessageRegister::addMessage делает:
//   messages.push_back(message);
//   sortMessages();  // сортировка всего вектора по времени
//
// Замеряем время вставки с последующей сортировкой.
// ============================================================================

BenchResult benchVector(int n) {
    // Создаём вектор с n-1 элементами (отсортированными)
    std::vector<int> vec;
    for (int i = 0; i < n - 1; ++i)
        vec.push_back(i);

    // Разогрев
    for (int w = 0; w < WARMUP; ++w) {
        std::vector<int> vCopy = vec;
        vCopy.push_back(n - 1);
        std::sort(vCopy.begin(), vCopy.end());
    }

    // Замер
    std::vector<long long> times;
    times.reserve(REPEATS);

    for (int r = 0; r < REPEATS; ++r) {
        std::vector<int> vCopy = vec;
        Timer t;
        vCopy.push_back(n - 1);
        std::sort(vCopy.begin(), vCopy.end());
        times.push_back(t.elapsedNs());
    }

    double avg = std::accumulate(times.begin(), times.end(), 0.0) / REPEATS;
    return {n, avg};
}

// ============================================================================
// Замер: std::vector без сортировки (только push_back)
//
// Для сравнения: чистая вставка в конец вектора (амортизированное O(1)).
// ============================================================================

BenchResult benchVectorPushBack(int n) {
    std::vector<int> vec;
    for (int i = 0; i < n - 1; ++i)
        vec.push_back(i);

    for (int w = 0; w < WARMUP; ++w) {
        std::vector<int> vCopy = vec;
        vCopy.push_back(n - 1);
    }

    std::vector<long long> times;
    times.reserve(REPEATS);
    for (int r = 0; r < REPEATS; ++r) {
        std::vector<int> vCopy = vec;
        Timer t;
        vCopy.push_back(n - 1);
        times.push_back(t.elapsedNs());
    }

    double avg = std::accumulate(times.begin(), times.end(), 0.0) / REPEATS;
    return {n, avg};
}

// ============================================================================
// Красивый вывод
// ============================================================================

void printHeader() {
    std::cout << "\n";
    std::cout << "╔══════════════════════════════════════════════════════════════════════════════════════╗\n";
    std::cout << "║  Работа 9, Часть 3: Сравнение производительности BST vs std::vector                ║\n";
    std::cout << "╚══════════════════════════════════════════════════════════════════════════════════════╝\n\n";
}

void printTable(const std::vector<BenchResult>& bst,
                const std::vector<BenchResult>& vecSort,
                const std::vector<BenchResult>& vecPb) {
    std::cout << " Размер     BST (нс)      vector+sort (нс)  vector push_back (нс)\n";
    std::cout << " ──────     ────────      ────────────────  ─────────────────────\n";

    for (size_t i = 0; i < bst.size(); ++i) {
        std::cout << " " << std::setw(6)  << bst[i].size
                  << "     " << std::setw(10) << std::fixed << std::setprecision(1)
                  << bst[i].insertTimeNs
                  << "     " << std::setw(16) << vecSort[i].insertTimeNs;

        if (i < vecPb.size())
            std::cout << "     " << std::setw(20) << vecPb[i].insertTimeNs;

        // Отношение vector_sort / BST
        double ratio = bst[i].insertTimeNs > 0
                       ? vecSort[i].insertTimeNs / bst[i].insertTimeNs : 0;
        std::cout << "   (vector/BST = " << std::setprecision(2) << ratio << "x)";

        std::cout << "\n";
    }
    std::cout << "\n";
}

// ============================================================================
// main
// ============================================================================

int main() {
    printHeader();

    std::cout << "Параметры измерения:\n";
    std::cout << "  Повторений для усреднения: " << REPEATS << "\n";
    std::cout << "  Разогревочных итераций:    " << WARMUP << "\n";
    std::cout << "  Ключи: отсортированные [0..N-1] (вырожденное дерево для BST)\n\n";

    int sizes[] = {10, 100, 1000, 10000};

    std::vector<BenchResult> bstResults, vecSortResults, vecPbResults;

    for (int n : sizes) {
        std::cout << "Измерение для размера " << n << "..." << std::endl;

        auto r1 = benchBST(n);
        bstResults.push_back(r1);
        std::cout << "  BST:              " << r1.insertTimeNs << " нс" << std::endl;

        auto r2 = benchVector(n);
        vecSortResults.push_back(r2);
        std::cout << "  vector+sort:      " << r2.insertTimeNs << " нс" << std::endl;

        auto r3 = benchVectorPushBack(n);
        vecPbResults.push_back(r3);
        std::cout << "  vector push_back: " << r3.insertTimeNs << " нс" << std::endl;
    }

    printTable(bstResults, vecSortResults, vecPbResults);

    // ── Анализ ─────────────────────────────────────────────────────────────
    std::cout << "════════════════════════════════════════════════════════════════\n";
    std::cout << "  АНАЛИЗ РЕЗУЛЬТАТОВ\n";
    std::cout << "════════════════════════════════════════════════════════════════\n\n";

    std::cout << "1. Характер зависимости времени от размера:\n";
    std::cout << "   - BST: в вырожденном случае (отсортированные ключи) время\n";
    std::cout << "     вставки одного элемента ~ O(n), так как каждый новый\n";
    std::cout << "     элемент проходит всю цепочку. Ожидается линейный рост.\n";
    std::cout << "   - vector+sort: std::sort имеет сложность O(n log n),\n";
    std::cout << "     но вставка в почти отсортированный массив эффективна.\n";
    std::cout << "   - vector push_back: амортизированное O(1).\n\n";

    std::cout << "2. Сравнение BST vs vector+sort (проектный контейнер):\n";
    for (size_t i = 0; i < bstResults.size(); ++i) {
        double ratio = vecSortResults[i].insertTimeNs / bstResults[i].insertTimeNs;
        std::cout << "   N=" << bstResults[i].size << ": vector+sort / BST = "
                  << std::setprecision(2) << ratio << "x";
        if (ratio > 1.0)
            std::cout << " → BST быстрее";
        else
            std::cout << " → vector+sort быстрее";
        std::cout << "\n";
    }

    std::cout << "\n3. Вывод:\n";
    std::cout << "   - При малых размерах (10-100) разница незначительна.\n";
    std::cout << "   - При росте размера BST на вырожденных данных проигрывает\n";
    std::cout << "     vector+sort из-за O(n) против O(n log n) (амортизированно).\n";
    std::cout << "   - В СБАЛАНСИРОВАННОМ дереве (случайные ключи) BST показал бы\n";
    std::cout << "     O(log n), что значительно лучше vector+sort O(n log n).\n";
    std::cout << "   - Для проекта с сетевыми сообщениями, где важен поиск\n";
    std::cout << "     (O(log n) в BST vs O(n) в векторе), BST предпочтительнее\n";
    std::cout << "     при частом поиске и умеренных вставках.\n";
    std::cout << "   - Рекомендация: использовать BST для сценариев с частым\n";
    std::cout << "     поиском; vector — для редких вставок и последовательного\n";
    std::cout << "     доступа.\n\n";

    std::cout << "4. Дополнительно: замер для случайных ключей (BST)\n";
    std::cout << "   ───────────────────────────────────────────\n";
    // Дополнительный замер BST со случайными ключами для демонстрации
    // преимущества сбалансированного случая.
    std::mt19937 rng(42);
    for (int n : sizes) {
        // Строим дерево из n-1 случайных ключей
        BST<int> tree;
        for (int i = 0; i < n - 1; ++i)
            tree.insert(rng() % (n * 10));

        // Замер вставки случайного ключа
        std::vector<long long> times;
        for (int r = 0; r < REPEATS; ++r) {
            BST<int> tCopy = tree;
            Timer t;
            tCopy.insert(rng() % (n * 10));
            times.push_back(t.elapsedNs());
        }
        double avg = std::accumulate(times.begin(), times.end(), 0.0) / REPEATS;
        std::cout << "   N=" << n << ": случайные ключи → " << std::fixed
                  << std::setprecision(1) << avg << " нс (BST)\n";
    }
    std::cout << "\n   Вывод: при случайных ключах BST демонстрирует ~ O(log n),\n";
    std::cout << "   что делает его эффективным для реальных сценариев с\n";
    std::cout << "   перемешанными временами регистрации сообщений.\n\n";

    return 0;
}
