% nvim: set syntax=prolog

% AoC 2026 Day 4

:- use_module(library(clpfd)).
:- consult('../helper.pl').
:- ['input_05.pl'].

% Number / List manipulation
value_to_number([], 0).
value_to_number(L, N) :-
    append(R, [A], L), !,
    value_to_number(R, N1),
    N #= N1 * 10 + A, !.

number_to_value(0, [0]).
number_to_value(N, [N]) :- N < 10, !.
number_to_value(N, V) :-
    N1 #= N // 10,
    N2 #= N mod 10,
    number_to_value(N1, V1),
    append(V1, [N2], V), !.

dec_to_oct(D, O) :-
    format(atom(A), '~8r', [D]),
    atom_number(A, O), !.

replace([], _, _, []).
replace([A|L], B, C, [A|L1]) :-
    A \= B, !,
    replace(L, B, C, L1).
replace([B|L], B, C, [C|L1]) :-
    replace(L, B, C, L1).

% Core logic of pressing a button
press_button_(V, button(bksp), [0]) :- length(V, 1), !.
press_button_(V, button(bksp), V1) :- append(V1, [_], V), !.
press_button_(V, button(oct), V1)  :-
    value_to_number(V, N),
    dec_to_oct(N, O),
    number_to_value(O, V1), !.
press_button_([0], button(N), [N]) :- N < 10, !.
press_button_(V, button(N), V1) :-
    append(V, [N], V1), !.
press_button_(V, button(m, A), V1) :-
    value_to_number(V, N),
    N1 #= N * A,
    number_to_value(N1, V1), !.
press_button_(V, button(d, A), V1) :-
    value_to_number(V, N),
    N1 #= N // A,
    number_to_value(N1, V1), !.
press_button_(V, button(A, B), V1) :- replace(V, A, B, V1), !.

press_button(B, V, V1) :-
    press_button_(V, B, V1),
    length(V1, Len),
    Len #=< 4, !.
press_button(_, V, V).


% Task 1 helper
three_times(Buttons, [B]) :- member(B, Buttons).
three_times(Buttons, [B1, B2]) :-
    member(B1, Buttons), member(B2, Buttons).
three_times(Buttons, [B1, B2, B3]) :-
    member(B1, Buttons), member(B2, Buttons), member(B3, Buttons).

task_1_aux(Buttons, N) :-
    three_times(Buttons, Bs),
    foldl(press_button, Bs, [0], V),
    value_to_number(V, N).
test_1_no_sum_(Case, Ns) :-
    input(Case, Buttons),
    setof(N, task_1_aux(Buttons, N), Ns).
test_1_(Case, Res) :-
    test_1_no_sum_(Case, Ns),
    sum_list(Ns, Res).

task_1_test(Res) :- test_1_(test, Res).
task_1(Res) :- test_1_(real, Res).

% Task 2 helper
proceed_once(Buttons, CurrN, NewN) :-
    number_to_value(CurrN, CurrV),
    member(B, Buttons),
    press_button(B, CurrV, NewV),
    value_to_number(NewV, NewN).

task_2_aux_(_, [], []).
task_2_aux_(Buttons, [CurrN|Ns], R) :-
    setof(NewN, proceed_once(Buttons, CurrN, NewN), NewNs),
    task_2_aux_(Buttons, Ns, R1),
    union(NewNs, R1, R).

task_2_aux(Buttons, Ns, Res) :-
    task_2_aux_(Buttons, Ns, NewNs),
    length(Ns, Len1),
    length(NewNs, Len2),
    Len1 #\= Len2, !,
    task_2_aux(Buttons, NewNs, Res).
task_2_aux(_, Ns, Ns).

task_2_(Case, Res) :-
    input(Case, Buttons),
    task_2_aux(Buttons, [0], NewNs),
    sum_list(NewNs, Res).

task_2_test(Res) :- task_2_(test, Res).
task_2(Res) :- task_2_(real, Res).
