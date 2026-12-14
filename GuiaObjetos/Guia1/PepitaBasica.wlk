object pepita {
  var julesDisponibles = 100
  const costofijo = 10

  method julesDisponibles() = julesDisponibles

  method volar(distanciaKM) {
    julesDisponibles = julesDisponibles - (costofijo + distanciaKM)
  }
}