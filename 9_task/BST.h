#ifndef BST_H
#define BST_H

// ============================================================================
// BST.h — Бинарное дерево поиска на C++
//
// Реализация, следующая прототипу на Haskell (работа 8):
//   - Параметризовано типом ключа T (требуется operator<)
//   - Дубликаты не допускаются
//   - Поддержка: insert, search, delete, size, height, обходы, min/max
//
// Соответствие Haskell → C++:
//   data BST a = Empty | Node key left right  →  шаблонный класс с Node*
//   insert, search, delete                    →  методы класса
//   size, height                              →  методы (рекурсивные)
//   inOrder, preOrder, postOrder              →  методы обхода
//   minimumBST, maximumBST                    →  minimum, maximum
//   fromList, toList                          →  конструктор + toVector
//
// Сложность операций: O(h), где h — высота дерева.
// ============================================================================

#include <vector>
#include <functional>
#include <stdexcept>
#include <sstream>
#include <string>

template <typename T>
class BST {
private:
    // Узел дерева (аналог data Node = Node key left right)
    struct Node {
        T   key;
        Node* left;
        Node* right;

        Node(const T& k) : key(k), left(nullptr), right(nullptr) {}
        Node(const T& k, Node* l, Node* r) : key(k), left(l), right(r) {}
    };

    Node* root;   // корень дерева (Empty = nullptr)

    // ── Вспомогательные рекурсивные функции ───────────────────────────────

    // Рекурсивная вставка (аналог insert в Haskell)
    Node* insertRec(Node* node, const T& x) {
        if (!node)                     // Empty → Node x Empty Empty
            return new Node(x);
        if (x < node->key)             // x < k → Node k (insert x l) r
            node->left = insertRec(node->left, x);
        else if (node->key < x)        // x > k → Node k l (insert x r)
            node->right = insertRec(node->right, x);
        // иначе: x == key → дубликат, не вставляем
        return node;
    }

    // Рекурсивный поиск
    bool searchRec(Node* node, const T& x) const {
        if (!node) return false;
        if (x < node->key)
            return searchRec(node->left, x);
        else if (node->key < x)
            return searchRec(node->right, x);
        else
            return true;  // x == key
    }

    // Рекурсивное удаление
    Node* deleteRec(Node* node, const T& x) {
        if (!node) return nullptr;

        if (x < node->key) {
            node->left = deleteRec(node->left, x);
        } else if (node->key < x) {
            node->right = deleteRec(node->right, x);
        } else {
            // x == key: удаляем этот узел
            // merge l r (как в Haskell)
            if (!node->left) {
                Node* rightChild = node->right;
                delete node;
                return rightChild;
            }
            if (!node->right) {
                Node* leftChild = node->left;
                delete node;
                return leftChild;
            }
            // Два потомка: extractMin из правого поддерева
            Node* successor = extractMin(node->right);
            successor->left = node->left;
            if (successor != node->right)
                successor->right = node->right;
            else
                successor->right = node->right->right; // уже извлечён
            delete node;
            return successor;
        }
        return node;
    }

    // Извлечь минимальный узел (и вернуть его, удалив из дерева)
    // Аналог extractMin в Haskell
    Node* extractMin(Node*& node) {
        if (!node->left) {
            Node* minNode = node;
            node = node->right;
            return minNode;
        }
        return extractMin(node->left);
    }

    // Рекурсивный размер
    int sizeRec(Node* node) const {
        return node ? 1 + sizeRec(node->left) + sizeRec(node->right) : 0;
    }

    // Рекурсивная высота
    int heightRec(Node* node) const {
        if (!node) return 0;
        return 1 + std::max(heightRec(node->left), heightRec(node->right));
    }

    // Рекурсивный inorder обход
    void inOrderRec(Node* node, std::vector<T>& result) const {
        if (!node) return;
        inOrderRec(node->left, result);
        result.push_back(node->key);
        inOrderRec(node->right, result);
    }

    // Рекурсивный preorder обход
    void preOrderRec(Node* node, std::vector<T>& result) const {
        if (!node) return;
        result.push_back(node->key);
        preOrderRec(node->left, result);
        preOrderRec(node->right, result);
    }

    // Рекурсивный postorder обход
    void postOrderRec(Node* node, std::vector<T>& result) const {
        if (!node) return;
        postOrderRec(node->left, result);
        postOrderRec(node->right, result);
        result.push_back(node->key);
    }

    // Рекурсивное удаление всех узлов
    void clearRec(Node* node) {
        if (!node) return;
        clearRec(node->left);
        clearRec(node->right);
        delete node;
    }

    // Рекурсивное копирование
    Node* copyRec(Node* node) {
        if (!node) return nullptr;
        return new Node(node->key, copyRec(node->left), copyRec(node->right));
    }

    // Поиск минимального ключа
    Node* minimumRec(Node* node) const {
        if (!node) return nullptr;
        while (node->left)
            node = node->left;
        return node;
    }

    // Поиск максимального ключа
    Node* maximumRec(Node* node) const {
        if (!node) return nullptr;
        while (node->right)
            node = node->right;
        return node;
    }

public:
    // ── Конструкторы / деструктор / копирование ──────────────────────────

    BST() : root(nullptr) {}                           // empty :: BST a

    BST(const BST& other) : root(nullptr) {            // копирование
        root = copyRec(other.root);
    }

    BST(BST&& other) noexcept : root(other.root) {     // перемещение
        other.root = nullptr;
    }

    ~BST() { clear(); }

    BST& operator=(const BST& other) {
        if (this != &other) {
            clear();
            root = copyRec(other.root);
        }
        return *this;
    }

    BST& operator=(BST&& other) noexcept {
        if (this != &other) {
            clear();
            root = other.root;
            other.root = nullptr;
        }
        return *this;
    }

    // ── Базовые операции (аналоги Haskell API) ────────────────────────────

    // isEmpty :: BST a -> Bool
    bool isEmpty() const { return root == nullptr; }

    // insert :: Ord a => a -> BST a -> BST a
    void insert(const T& x) {
        root = insertRec(root, x);
    }

    // search / contains :: Ord a => a -> BST a -> Bool
    bool search(const T& x) const {
        return searchRec(root, x);
    }
    bool contains(const T& x) const { return search(x); }

    // delete :: Ord a => a -> BST a -> BST a
    void remove(const T& x) {
        root = deleteRec(root, x);
    }
    // (синоним для совместимости)
    void deleteKey(const T& x) { remove(x); }

    // size :: BST a -> Int
    int size() const { return sizeRec(root); }

    // height :: BST a -> Int
    int height() const { return heightRec(root); }

    // minimumBST :: BST a -> Maybe a
    const T* minimum() const {
        Node* m = minimumRec(root);
        return m ? &m->key : nullptr;
    }

    // maximumBST :: BST a -> Maybe a
    const T* maximum() const {
        Node* m = maximumRec(root);
        return m ? &m->key : nullptr;
    }

    // ── Обходы дерева ─────────────────────────────────────────────────────

    // toList / inOrder :: BST a -> [a] (отсортированный порядок)
    std::vector<T> inOrder() const {
        std::vector<T> result;
        inOrderRec(root, result);
        return result;
    }
    std::vector<T> toVector() const { return inOrder(); }

    // preOrder :: BST a -> [a]
    std::vector<T> preOrder() const {
        std::vector<T> result;
        preOrderRec(root, result);
        return result;
    }

    // postOrder :: BST a -> [a]
    std::vector<T> postOrder() const {
        std::vector<T> result;
        postOrderRec(root, result);
        return result;
    }

    // ── fromList: создать дерево из вектора ───────────────────────────────

    void fromVector(const std::vector<T>& xs) {
        clear();
        for (const T& x : xs)
            insert(x);
    }

    // ── Очистка ───────────────────────────────────────────────────────────

    void clear() {
        clearRec(root);
        root = nullptr;
    }

    // ── Вспомогательные ───────────────────────────────────────────────────

    // Применить функцию f к каждому элементу в порядке in-order
    void forEach(std::function<void(const T&)> f) const {
        forEachRec(root, f);
    }

private:
    void forEachRec(Node* node, std::function<void(const T&)> f) const {
        if (!node) return;
        forEachRec(node->left, f);
        f(node->key);
        forEachRec(node->right, f);
    }
};

#endif // BST_H
