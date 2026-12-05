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
estaEn(Linea, Estacion) :-
    linea(Linea, Estaciones),
    member(Estacion, Estaciones).
distancia(Estacion1, Estacion2, Distancia) :-
    mismaLinea(Estacion1, Estacion2),
    nth1(Posicion1, Estaciones, Estacion1),
    nth1(Posicion2, Estaciones, Estacion2),
    Distancia is abs(Posicion1 - Posicion2).
mismaLinea(Estacion1, Estacion2) :-
    estaEn(Linea, Estacion1),
    estaEn(Linea, Estacion2).
mismaAltura(Estacion1, Estacion2) :-
    linea(Linea1, Estaciones1),
    estaEn(Linea1, Estacion1),
    linea(Linea2, Estaciones2),
    estaEn(Linea2, Estacion2),
    nth1(Posicion, Estaciones1, Estacion1),
    nth1(Posicion, Estaciones2, Estacion2).
viajeFacil(Estacion1, Estacion2) :-
    mismaLinea(Estacion1, Estacion2).
viajeFacil(Estacion1, Estacion2) :-
    combinacion(Combinacion),
    member(EstacionIntermedia1, Combinacion),
    member(EstacionIntermedia2, Combinacion),
    mismaLinea(Estacion1, EstacionIntermedia1),
    mismaLinea(Estacion2, EstacionIntermedia2).
/*Viajes*/
vuelo(ARG845, 30, [escala(rosario,0), tramo(2), escala(buenosAires,0)]).
vuelo(MH101, 95, [escala(kualaLumpur,0), tramo(9), escala(capeTown,2),tramo(15), escala(buenosAires,0)]).
vuelo(DLH470, 60, [escala(berlin,0), tramo(9), escala(washington,2), tramo(2), escala(nuevaYork,0)]).
vuelo(AAL1803, 250, [escala(nuevaYork,0), tramo(1), escala(washington,2),tramo(3), escala(ottawa,3), tramo(15), escala(londres,4), tramo(1),escala(paris,0)]).
vuelo(BLE849, 175, [escala(paris,0), tramo(2), escala(berlin,1), tramo(3),escala(kiev,2), tramo(2), escala(moscu,4), tramo(5), escala(seul,2), tramo(3), escala(tokyo,0)]).
vuelo(NPO556, 150, [escala(kiev,0), tramo(1), escala(moscu,3), tramo(5),escala(nuevaDelhi,6), tramo(2), escala(hongKong,4), tramo(2), escala(shanghai,5), tramo(3), escala(tokyo,0)]).
vuelo(DSM3450, 75, [escala(santiagoDeChile,0), tramo(1), escala(buenosAires,2), tramo(7), escala(washington,4), tramo(15), escala(berlin,3), tramo(15), escala(tokyo,0)]).
tiempoTotalVuelo(CodigoDeVuelo, TiempoTotal) :-
    tiempoEscalas(CodigoDeVuelo, TotalEscalas),
    tiempoVuelos(CodigoDeVuelo, TotalVuelos),
    TiempoTotal is TotalEscalas + TotalVuelos.
tiempoEscalas(CodigoDeVuelo, TiempoEscala) :-
    vuelo(CodigoDeVuelo, _, TrayectoCompleto),
    findall(Tiempo, member(escala(_, Tiempo), TrayectoCompleto), Esperas),
    sum_list(Esperas, TotalEsperas),
    TiempoEscala is TotalEsperas.
tiempoVuelos(CodigoDeVuelo, TiempoVuelos) :-
    vuelo(CodigoDeVuelo, _, TrayectoCompleto),
    findall(Tiempo, member(tramo(Tiempo), TrayectoCompleto), Vuelos),
    sum_list(Vuelos, TotalVuelos),
    TiempoVuelos is TotalVuelos.
escalaAburrida(Codigo, Escala) :-
    vuelo(Codigo, _, TrayectoCompleto),
    member(escala(Escala, Tiempo), TrayectoCompleto),
    Tiempo > 3.
ciudadesAburridas(CodigoDeVuelo, CiudadesAburridas) :-
    findall(Ciudad, escalaAburrida(CodigoDeVuelo, Ciudad), Ciudades),
    list_to_set(Ciudades, CiudadesAburridas).
