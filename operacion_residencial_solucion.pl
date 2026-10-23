%% Operación Residencial — solución de referencia (SOLO DOCENTE)
%% Ejecutar:  swipl -q -s operacion_residencial_solucion.pl -g demo -t halt
%%
%% Solución única:
%%   casa(1, blanca, ana,   agua,  gato)
%%   casa(2, verde,  beto,  cafe,  perro)
%%   casa(3, roja,   carla, leche, pez)
%%   casa(4, azul,   diego, te,    loro)
%%
%% Pregunta del briefing: ¿quién tiene el pez?  → carla
%%
%% Clave de deducción (para el docente):
%%  1+2  → casa 1 = blanca + ana
%%  3+5  → beto vive en verde y bebe café
%%  4    → verde inmediatamente a la izquierda de roja
%% 12+10 → casa 4 bebe té y tiene loro
%%  9    → diego en azul; con 4 fija (verde,roja)=(2,3) → casa 4 = azul+diego
%%  6+11 → carla bebe leche y tiene pez → casa 3
%%  8    → gato bebe agua → ana (casa 1)
%%  resto → beto tiene perro; pista 7 confirma vecinos

:- use_module(library(lists)).

%% ========== Versión A: hechos + reglas (nivel del curso) ==========

%% Dominio
persona(ana).
persona(beto).
persona(carla).
persona(diego).

color(blanca).
color(verde).
color(roja).
color(azul).

bebida(agua).
bebida(cafe).
bebida(leche).
bebida(te).

mascota(gato).
mascota(perro).
mascota(pez).
mascota(loro).

%% Hechos de la solución (lo que el alumno debe descubrir)
vive_en(ana, 1).
vive_en(beto, 2).
vive_en(carla, 3).
vive_en(diego, 4).

color_casa(1, blanca).
color_casa(2, verde).
color_casa(3, roja).
color_casa(4, azul).

bebe(ana, agua).
bebe(beto, cafe).
bebe(carla, leche).
bebe(diego, te).

tiene(ana, gato).
tiene(beto, perro).
tiene(carla, pez).
tiene(diego, loro).

%% Reglas de consulta
dueno_del_pez(P) :- tiene(P, pez).

color_de(Persona, Color) :-
    vive_en(Persona, N),
    color_casa(N, Color).

vecinos(P1, P2) :-
    vive_en(P1, N1),
    vive_en(P2, N2),
    abs(N1 - N2) =:= 1.

bebe_en_casa(N, B) :-
    vive_en(P, N),
    bebe(P, B).

mascota_en_casa(N, M) :-
    vive_en(P, N),
    tiene(P, M).

%% Perfil completo de una persona
perfil(P, N, Color, Bebida, Mascota) :-
    vive_en(P, N),
    color_casa(N, Color),
    bebe(P, Bebida),
    tiene(P, Mascota).

%% ========== Versión B: buscador (misión extra / listas) ==========

izquierda(A, B, Casas) :-
    nth1(I, Casas, A),
    nth1(J, Casas, B),
    J =:= I + 1.

vecino(A, B, Casas) :- izquierda(A, B, Casas).
vecino(A, B, Casas) :- izquierda(B, A, Casas).

buscar(Casas) :-
    Casas = [
        casa(1, C1, P1, B1, M1),
        casa(2, C2, P2, B2, M2),
        casa(3, C3, P3, B3, M3),
        casa(4, C4, P4, B4, M4)
    ],
    permutation([blanca, verde, roja, azul], [C1,C2,C3,C4]),
    permutation([ana, beto, carla, diego],   [P1,P2,P3,P4]),
    permutation([agua, cafe, leche, te],     [B1,B2,B3,B4]),
    permutation([gato, perro, pez, loro],    [M1,M2,M3,M4]),
    %% pistas
    member(casa(1, _, ana, _, _), Casas),
    member(casa(_, blanca, ana, _, _), Casas),
    member(casa(_, _, beto, cafe, _), Casas),
    izquierda(casa(_, verde, _, _, _), casa(_, roja, _, _, _), Casas),
    member(casa(_, verde, _, cafe, _), Casas),
    member(casa(_, _, carla, leche, _), Casas),
    vecino(casa(_, _, _, _, perro), casa(_, _, _, agua, _), Casas),
    member(casa(_, _, _, agua, gato), Casas),
    member(casa(_, azul, diego, _, _), Casas),
    member(casa(_, _, _, te, loro), Casas),
    member(casa(_, _, carla, _, pez), Casas),
    member(casa(4, _, _, te, _), Casas).

demo :-
    format('--- Versión A (hechos) ---~n', []),
    forall(perfil(P, N, C, B, M),
           format('  ~w: casa ~w, ~w, bebe ~w, tiene ~w~n', [P,N,C,B,M])),
    dueno_del_pez(Pez),
    format('Dueño del pez: ~w~n', [Pez]),
    format('~n--- Versión B (buscador) ---~n', []),
    findall(Casas, buscar(Casas), Todas),
    length(Todas, NSol),
    format('Soluciones: ~w~n', [NSol]),
    Todas = [S|_],
    maplist(writeln, S).
