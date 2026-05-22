cmake_minimum_required(VERSION 3.10)
project(work9_bst)

set(CMAKE_CXX_STANDARD 11)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} -O2")

# Часть 2: Тесты BST на C++
add_executable(BSTTests BSTTests.cpp)
target_include_directories(BSTTests PRIVATE .)

# Часть 3: Бенчмарк сравнения BST vs std::vector
add_executable(benchmark benchmark.cpp)
target_include_directories(benchmark PRIVATE .)
