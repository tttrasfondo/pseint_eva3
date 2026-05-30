// ============================================================
// FUNCION 1: MostrarMenu
// ============================================================
Funcion retornoOption <- MostrarMenu
    optionLocal <- 0
    
    Escribir "============================================="
    Escribir "  1. Registrar nueva venta"
    Escribir "  2. Calcular total con descuento"
    Escribir "  3. Mostrar resumen de venta"
    Escribir "  4. Salir"
    Escribir "============================================="
    Escribir "  Ingresa tu opción: "
    Leer optionLocal
    
    retornoOption <- optionLocal
FinFuncion

// ============================================================
// FUNCION 2: RegistrarVenta (CON VALIDACIÓN DE NOMBRE)
// Valida que el nombre tenga al menos una letra (no solo números)
// ============================================================
Funcion RegistrarVenta(nombre Por Referencia, cantidad Por Referencia, precio Por Referencia, estadoVenta Por Referencia)
    
    cantidadValida <- Falso
    precioValido <- Falso
    nombreValido <- Falso
    tieneLetra <- Falso
    caracter <- ""
    uzunombre <- 0
    i <- 0
    
    Escribir "--- REGISTRO DE PRODUCTO ---"
    
    // Ciclo de validación para el nombre
    Mientras nombreValido = Falso Hacer
        Escribir "Nombre del producto: "
        Leer nombre
        
        uzunombre <- Longitud(nombre)
        tieneLetra <- Falso
        i <- 1
        
        // Recorrer cada carácter para buscar al menos una letra
        Mientras i <= uzunombre Hacer
            caracter <- SubCadena(nombre, i, i)
            
            Si caracter >= "A" Y caracter <= "Z" O caracter >= "a" Y caracter <= "z" Entonces
                tieneLetra <- Verdadero
            FinSi
            
            i <- i + 1
        FinMientras
        
        Si Longitud(nombre) = 0 Entonces
            Escribir " [ERROR] El nombre no puede estar vacío."
        Sino
            Si tieneLetra = Verdadero Entonces
                nombreValido <- Verdadero
            Sino
                Escribir " [ERROR] El nombre debe contener al menos una letra. No puedes ingresar solo números."
            FinSi
        FinSi
    FinMientras
    
    // Ciclo de validación para cantidad
    Mientras cantidadValida = Falso Hacer
        Escribir "Cantidad de unidades: "
        Leer cantidad
        Si cantidad > 0 Entonces
            cantidadValida <- Verdadero
        Sino
            Escribir " [ERROR] La cantidad debe ser mayor a 0."
        FinSi
    FinMientras
    
    // Ciclo de validación para precio
    Mientras precioValido = Falso Hacer
        Escribir "Precio unitario: "
        Leer precio
        Si precio > 0 Entonces
            precioValido <- Verdadero
        Sino
            Escribir " [ERROR] El precio debe ser positivo."
        FinSi
	FinMientras
	
	
	estadoVenta <- Verdadero
	Escribir " [EXITO] Producto registrado correctamente en la memoria."
	
FinFuncion

// ============================================================
// FUNCION 3: CalcularTotalConDescuento
// Calcula subtotal, descuento, IVA y retorna total final
// ============================================================
Funcion totalFinal <- CalcularTotalConDescuento(cantidad, precio, descuentoPorReferencia Por Referencia, porcentajePorReferencia Por Referencia)
    
    subtotal <- 0.0
    descuentoPorcentaje <- 0.0
    montoDescuento <- 0.0
    subtotalConDescuento <- 0.0
    montoIVA <- 0.0
    totalFinal <- 0.0
    descuentoValido <- Falso
    
    subtotal <- cantidad * precio
    Escribir "Subtotal actual: $", subtotal
    
    // Validación del porcentaje de descuento (0 a 30%)
    Mientras descuentoValido = Falso Hacer
        Escribir "Ingresa porcentaje de descuento (0 a 30): "
        Leer descuentoPorcentaje
        
        Si descuentoPorcentaje < 0 Entonces
            Escribir " [ERROR] Un descuento no puede ser negativo."
        Sino
            Si descuentoPorcentaje > 30 Entonces
                Escribir " [ERROR] El descuento maximo corporativo es 30%."
            Sino
                descuentoValido <- Verdadero
            FinSi
        FinSi
    FinMientras
    
    // Cálculos matemáticos
    montoDescuento <- subtotal * (descuentoPorcentaje / 100)
    subtotalConDescuento <- subtotal - montoDescuento
    montoIVA <- subtotalConDescuento * 0.19  // IVA 19% Chile
    totalFinal <- subtotalConDescuento + montoIVA
    
    // Actualizar variables por referencia
    descuentoPorReferencia <- montoDescuento
    porcentajePorReferencia <- descuentoPorcentaje
    
    Escribir " [EXITO] Cálculos realizados internamente."
    Escribir "  Descuento aplicado: $", montoDescuento, " (", descuentoPorcentaje, "%)"
    Escribir "  Subtotal con descuento: $", subtotalConDescuento
    Escribir "  IVA (19%): $", montoIVA
    Escribir "  TOTAL FINAL: $", totalFinal
    
FinFuncion

// ============================================================
// FUNCION 4: MostrarResumen
// Muestra la boleta completa con descuento y IVA
// ============================================================
Funcion MostrarResumen(nombre, cantidad, precio, totalFinal, estadoVenta, descuentoMostrar, porcentajeMostrar)
    
    promedioPorUnidad <- 0.0
    subtotalOriginal <- 0.0
    subtotalConDesc <- 0.0
    montoIVA <- 0.0
    
    Si estadoVenta = Falso Entonces
        Escribir " [AVISO] No hay datos en la boleta para mostrar."
    Sino
        subtotalOriginal <- cantidad * precio
        subtotalConDesc <- subtotalOriginal - descuentoMostrar
        montoIVA <- subtotalConDesc * 0.19
        
        Escribir "============================================="
        Escribir "        BOLETA - JAGUAR RETAIL CHILE         "
        Escribir "============================================="
        Escribir "Producto              : ", nombre
        Escribir "Cantidad              : ", cantidad
        Escribir "Precio Unitario       : $", precio
        Escribir "Subtotal              : $", subtotalOriginal
        
        // MOSTRAR EL DESCUENTO
        Si porcentajeMostrar > 0 Entonces
            Escribir "Descuento (", porcentajeMostrar, "%)  : $", descuentoMostrar
            Escribir "Subtotal con descuento: $", subtotalConDesc
        Sino
            Escribir "Descuento           : $0 (Sin descuento)"
            Escribir "Subtotal con descuento: $", subtotalConDesc
        FinSi
        
        Escribir "IVA (19%)             : $", montoIVA
        Escribir "---------------------------------------------"
        Escribir "TOTAL A PAGAR         : $", totalFinal
        Escribir "---------------------------------------------"
        
        // Costo promedio por unidad
        Si cantidad > 0 Entonces
            promedioPorUnidad <- totalFinal / cantidad
            Escribir "Costo promedio por unidad: $", promedioPorUnidad
        Sino
            Escribir " [ERROR] No se puede dividir por cero para sacar el promedio."
        FinSi
        Escribir "============================================="
    FinSi
FinFuncion

Algoritmo SistemaVentasJaguar
    
    // 1. INICIALIZACIÓN DE VARIABLES GLOBALES
    productoNombre <- ""
    productoCantidad <- 0
    productoPrecio <- 0.0
    totalCalculado <- 0.0
    descuentoAplicado <- 0.0
    porcentajeDescuento <- 0.0
    hayVenta <- Falso
    continuarSistema <- Verdadero
    option <- 0
    pausaLocal <- ""
    
    Escribir "Bienvenido al Sistema de Gestion de Ventas - Jaguar Retail"
    
    // 2. CICLO PRINCIPAL (Mientras) - Mantiene el menú activo
    Mientras continuarSistema = Verdadero Hacer
        
        option <- MostrarMenu
        
        // 3. DECISIONES COMPLEJAS (Segun)
        Segun option Hacer
            1:
                RegistrarVenta(productoNombre, productoCantidad, productoPrecio, hayVenta)
            2:
                Si hayVenta = Verdadero Entonces
                    totalCalculado <- CalcularTotalConDescuento(productoCantidad, productoPrecio, descuentoAplicado, porcentajeDescuento)
                Sino
                    Escribir " [ERROR] Debes registrar una venta primero (Opción 1)."
                FinSi
            3:
                MostrarResumen(productoNombre, productoCantidad, productoPrecio, totalCalculado, hayVenta, descuentoAplicado, porcentajeDescuento)
            4:
                Escribir " Gracias por usar Jaguar Retail Chile. Cerrando..."
                continuarSistema <- Falso
            De Otro Modo:
                Escribir " [ERROR] Opción invalida. Selecciona un numero del 1 al 4."
        FinSegun
        
        Si continuarSistema = Verdadero Entonces
            Escribir " Presiona CUALQUIER TECLA para continuar..."
            Leer pausaLocal
        FinSi
        
    FinMientras
    
FinAlgoritmo
