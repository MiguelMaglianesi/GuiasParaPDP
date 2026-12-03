/*Saltos*/
puntajes(hernan,[3,5,8,6,9]).
puntajes(julio,[9,7,3,9,10,2]).
puntajes(ruben,[3,5,3,8,3]).
puntajes(roque,[7,10,10]).
obtuboPuntajeEnElSalto(Participante, Salto, Puntaje) :-
    puntajes(Participante, Puntajes),
    nth1(Salto, Puntajes, Puntaje).
estaDescalificado(Participante) :-
    puntajes(Participante, Puntajes),
    length(Puntajes, CantidadDeSaltos),
    CantidadDeSaltos > 5.
clasificaALaFinal(Participante) :-
    existeParticipante(Participante),
    not(estaDescalificado(Participante)),
    clasificoPorPuntaje(Participante).
existeParticipante(Participante) :-
    puntajes(Participante, _).
clasificoPorPuntaje(Participante) :-
    puntajes(Participante, Puntajes),
    sumlist(Puntajes, TotalPuntaje),
    TotalPuntaje >= 28.
clasificoPorPuntaje(Participante) :-
    destacaEnMasDeUnSalto(Participante).
destacaEnMasDeUnSalto(Participante) :-
    findall(Puntaje, tienePuntajeDestacadoDe(Participante, Puntaje), PuntajesDestacados),
    length(PuntajesDestacados, CantidadDeSaltosDestacados),
    CantidadDeSaltosDestacados > 1.
tienePuntajeDestacadoDe(Participante,Puntaje) :-
    puntajes(Participante, Puntajes),
    member(Puntaje, Puntajes),
    Puntaje >= 8.
/*Subtes*/
linea(a,[plazaMayo,peru,lima,congreso,miserere,rioJaneiro,primeraJunta,nazca]).
linea(b,[alem,pellegrini,callao,pueyrredonB,gardel,medrano,malabia,lacroze,losIncas,urquiza]).
linea(c,[retiro,diagNorte,avMayo,independenciaC,plazaC]).
linea(d,[catedral,nueveJulio,medicina,pueyrredonD,plazaItalia,carranza,congresoTucuman]).
linea(e,[bolivar,independenciaE,pichincha,jujuy,boedo,varela,virreyes]).
linea(h,[lasHeras,santaFe,corrientes,once,venezuela,humberto1ro,inclan,caseros]).
combinacion([lima, avMayo]).
combinacion([once, miserere]).
combinacion([pellegrini, diagNorte, nueveJulio]).
combinacion([independenciaC, independenciaE]).
combinacion([jujuy, humberto1ro]).
combinacion([santaFe, pueyrredonD]).
combinacion([corrientes, pueyrredonB]).
