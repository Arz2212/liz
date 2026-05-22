#!/usr/bin/env bash
# ================================================================
# run.sh — Скрипт для запуска, тестирования и демонстрации
# задачи поиска минимального остовного дерева (вариант 13)
# ================================================================
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
CYAN='\033[0;36m'
NC='\033[0m' # No Color

echo -e "${CYAN}============================================${NC}"
echo -e "${CYAN}  Минимальное остовное дерево (вариант 13)${NC}"
echo -e "${CYAN}  Prolog + Python${NC}"
echo -e "${CYAN}============================================${NC}"
echo

# Проверка зависимостей
echo -e "${YELLOW}[1/4] Проверка зависимостей...${NC}"

if ! command -v swipl &> /dev/null; then
    echo -e "${RED}Ошибка: SWI-Prolog (swipl) не найден.${NC}"
    echo "Установите: sudo apt install swi-prolog"
    exit 1
fi
echo -e "  ${GREEN}✓${NC} SWI-Prolog: $(swipl --version 2>&1 | head -1)"

if ! command -v python3 &> /dev/null; then
    echo -e "${RED}Ошибка: Python3 не найден.${NC}"
    exit 1
fi
echo -e "  ${GREEN}✓${NC} Python: $(python3 --version)"

# Проверка файлов
for f in mst.pl main.py test_mst.py; do
    if [[ ! -f "$f" ]]; then
        echo -e "${RED}Ошибка: файл $f не найден.${NC}"
        exit 1
    fi
done
echo -e "  ${GREEN}✓${NC} Все исходные файлы на месте"
echo

# Проверка Prolog
echo -e "${YELLOW}[2/4] Проверка Prolog-модуля...${NC}"
if timeout 10 swipl -s mst.pl -g "writeln('Prolog OK'),halt" 2>/dev/null | grep -q "Prolog OK"; then
    echo -e "  ${GREEN}✓${NC} Prolog-модуль загружен успешно"
else
    echo -e "  ${RED}✗${NC} Ошибка загрузки Prolog-модуля"
    exit 1
fi
echo

# Запуск тестов
echo -e "${YELLOW}[3/4] Запуск тестов...${NC}"
echo
if python3 test_mst.py; then
    echo
    echo -e "  ${GREEN}✓${NC} Все тесты пройдены"
else
    echo
    echo -e "  ${RED}✗${NC} Тесты не пройдены"
    exit 1
fi
echo

# Демонстрация
echo -e "${YELLOW}[4/4] Демонстрация (main.py)...${NC}"
echo
python3 main.py
echo

echo -e "${GREEN}============================================${NC}"
echo -e "${GREEN}  Готово! Все этапы выполнены успешно.${NC}"
echo -e "${GREEN}============================================${NC}"
