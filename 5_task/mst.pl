% ============================================================
% Поиск минимального остовного дерева (алгоритм Краскала)
% Вариант 13
% ============================================================

% mst(+Edges, -MstEdges, -TotalWeight)
% Edges — список edge(From, To, Weight) — неориентированные рёбра
% MstEdges — рёбра минимального остовного дерева
% TotalWeight — суммарный вес

mst(Edges, MstEdges, TotalWeight) :-
    vertices_from_edges(Edges, Vertices),
    length(Vertices, NV),
    findall(Weight-edge(U,V,Weight),
            member(edge(U,V,Weight), Edges),
            Pairs),
    keysort(Pairs, SortedPairs),
    pairs_values(SortedPairs, Sorted),
    init_parents(Vertices, Parents),
    kruskal(Sorted, NV, Parents, [], MstRev, 0, TotalWeight),
    reverse(MstRev, MstEdges).

% --- Все уникальные вершины графа ---
vertices_from_edges(Edges, Vertices) :-
    setof(V, U^W^(member(edge(U,V,W), Edges); member(edge(V,U,W), Edges)), Vertices).



% --- Инициализация: каждая вершина сама себе родитель ---
init_parents(Vertices, Parents) :-
    maplist([V,V-V]>>true, Vertices, Parents).

% ============================================================
% Алгоритм Краскала
% ============================================================
kruskal(_, NV, _, Mst, Mst, TW, TW) :-
    length(Mst, Len),
    Len =:= NV - 1, !.
kruskal([], _, _, Mst, Mst, TW, TW) :- !.
kruskal([edge(U,V,W)|Rest], NV, ParentsIn, AccIn, AccOut, TWIn, TWOut) :-
    find_root(U, ParentsIn, RU),
    find_root(V, ParentsIn, RV),
    ( RU \== RV ->
        % Добавляем ребро в MST, объединяем множества
        union_parent(RU, RV, ParentsIn, ParentsOut),
        TWNew is TWIn + W,
        kruskal(Rest, NV, ParentsOut,
                [edge(U,V,W)|AccIn], AccOut,
                TWNew, TWOut)
    ;
        % Пропускаем ребро (создало бы цикл)
        kruskal(Rest, NV, ParentsIn, AccIn, AccOut, TWIn, TWOut)
    ).

% ============================================================
% Union-Find (система непересекающихся множеств)
% ============================================================

% Поиск корня со сжатием пути (path compression)
find_root(X, Parents, Root) :-
    memberchk(X-PX, Parents),
    ( PX == X ->
        Root = X
    ;
        find_root(PX, Parents, Root)
    ).

% Объединение: делаем RU дочерним узлом RV
union_parent(RU, RV, ParentsIn, ParentsOut) :-
    select(RU-RU, ParentsIn, RV, ParentsOut).

% ============================================================
% Вспомогательный select с заменой значения
% ============================================================
select(Key-_, [Key-_|T], NewVal, [Key-NewVal|T]).
select(KV, [H|T], NewVal, [H|R]) :-
    select(KV, T, NewVal, R).
