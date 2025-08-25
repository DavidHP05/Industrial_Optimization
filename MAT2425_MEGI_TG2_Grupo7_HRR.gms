$eolCom #

option lp = cplex;


sets
    i   / Espana, Portugal, Francia, NorteAfrica /      #Mercados
    j    / A, B, C, D /                                 #Suministradores
    k    / R1, R2, R3 /                                 #Refinerias
    l   / gasolina, gasoil, queroseno /;                #Productos

Scalars
    m1 /100000/ #Mínimo de barriles comprados
    m2 /500000/ #Máximo de barriles comprados
        ;

parameters
    precio(j)         / A 47, B 49, C 53, D 51 /        # Precios de barriles segun suministrador
    
    transporte(j,k)   /                                 
                      A.R1 0.4, A.R2 0.3, A.R3 0.3,
                      B.R1 0.4, B.R2 0.4, B.R3 0.4,
                      C.R1 0.2, C.R2 0.5, C.R3 0.4,
                      D.R1 0.4, D.R2 0.3, D.R3 0.2 /    # Costes de transporte a refinerias
    
    rendimiento(j,l)  / 
                      A.gasolina 72, A.gasoil 35, A.queroseno 10,
                      B.gasolina 80, B.gasoil 37, B.queroseno 12,
                      C.gasolina 69, C.gasoil 50, C.queroseno 8,
                      D.gasolina 80, D.gasoil 20, D.queroseno 15 /  # Rendimiento materias obtenidas por barril

    demanda(l,i)      /
                      gasolina.Espana 20000000, gasolina.Portugal 10000000, gasolina.Francia 10000000, gasolina.NorteAfrica 25000000,
                      gasoil.Espana 15000000, gasoil.Portugal 6000000, gasoil.Francia 8000000, gasoil.NorteAfrica 10000000,
                      queroseno.Espana 10000000, queroseno.Portugal 3000000, queroseno.Francia 4000000, queroseno.NorteAfrica 12000000 / # Demanda de materias por pais
                      

    ingresos(l,i)     /
                      gasolina.Espana 0.5, gasolina.Portugal 0.45, gasolina.Francia 0.6, gasolina.NorteAfrica 0.55,
                      gasoil.Espana 0.45, gasoil.Portugal 0.55, gasoil.Francia 0.45, gasoil.NorteAfrica 0.35,
                      queroseno.Espana 0.15, queroseno.Portugal 0.10, queroseno.Francia 0.15, queroseno.NorteAfrica 0.12 /  # Ingresos netos por producto por pais

    manipulacion(l,k) /
                      gasolina.R1 0.021, gasolina.R2 0.011, gasolina.R3 0.013,
                      gasoil.R1 0.015, gasoil.R2 0.062, gasoil.R3 0.082,
                      queroseno.R1 0.010, queroseno.R2 0.033, queroseno.R3 0.041 /  #Costes de manipulacion de producto en cada refineria
                      ; 
    


positive variables
    x(j)        #Barriles comprados a cada suministrador
    y(j,k)      #Barriles enviados desde el suministrador j hasta la refineria k
    z(k,l,i)      #Cantidad de litros vendidos desde la refinería k, del producto l al pais i  
    
variable beneficio;   #El beneficio es la variable que buscamos maximizar para este problema
    
equations
    limite_compra_1(j)
    limite_compra_2(j)
    demanda_max(l,i)
    flujo_barriles(j)
    flujo_productos(k,l)
    ra
    obj; 
    

obj.. beneficio =e=
    sum((l,i), ingresos(l,i)*sum(k,z(k,l,i)))                                    #Ingresos netos
  - sum(j, x(j)*(precio(j)))                                            #Costes de compra
  - sum((j,k), transporte(j,k)*y(j,k))                                  #Costes de transporte
  - sum((l,k), manipulacion(l,k)*sum(j, rendimiento(j,l)*y(j,k)))       #Costes de manipulacion
  ;     
    
#Restricciones 1
limite_compra_1(j).. 
    x(j) =g= m1 ;     #Barriles vendidos debe ser mayor que m1 = 100000

limite_compra_2(j).. 
    x(j) =l= m2 ;     #Barriles vendidos debe ser menor que m2 = 500000

demanda_max(l,i).. 
    sum(k,z(k,l,i)) =l= demanda(l,i) ;   #No se puede vender a un país más productos del que su demanda solicita

flujo_barriles(j)..
    sum(k, y(j,k)) =l= x(j) ;   #La suma total de barriles enviados a las refinerias será menor o igual a los barriles comprados a los suministradores

flujo_productos(k,l)..
    sum(i, z(k,l,i)) =l= sum(j, rendimiento(j,l)*y(j,k));   #La suma total del producto vendido a cada país desde cada refinería es menor o igual que el total del producto producido en ella


#Restricciones 2

# La restricción 'ra' se ha añadido para mostrar otra solución del problema, ya que hemos visto que el problema tiene múltiples soluciones acotadas.
# Estamos forzando a que una variable sea no básica (en este caso es la variable de queroseno en Francia desde R1),
# ya que es nuestra candidata a variable que sale de la base

ra..
z("R1","queroseno", "Francia") =e= 0;

#El modelo1 se corresponde con la primera solución obtenida, sin la restricción 'ra'

model modelo1 /limite_compra_1,
    limite_compra_2,
    demanda_max,
    flujo_barriles,
    flujo_productos,
    obj/ ;
    
# Se fija la cantidad de queroseno en Francia (basado en la restricción 2) 
model modelo2 /limite_compra_1,
    limite_compra_2,
    demanda_max,
    flujo_barriles,
    flujo_productos,
    ra,
    obj/ ;
    
    
solve modelo1 using mip maximizing beneficio ;
* Calcular cuánto producto hemos producido de cada uno, para poder hacer mejor las comprobaciones
Parameters totalProducido(l);
# La siguiente línea de código se usa para comprobar resultados y entender mejor el funcionamiento del programa
totalProducido(l) = sum(j, rendimiento(j,l)*sum(k, y.l(j,k)));
* Mostrar los valores
display x.l, y.l, z.l, beneficio.l, totalProducido;

#Segunda solución 
solve modelo2 using mip maximizing beneficio ;
display x.l, y.l, z.l, beneficio.l ;

*Segunda parte de la práctica------------------------------------------------------------------------------------------------------------
parameters
    #M(k)              /R1 10000000, R2 10000000, R3 10000000/       ¡¡¡¡¡¡QUITAR!!!!!!           
    coste_fijo(k)     / R1 500000, R2 700000, R3 750000/        #Costes fijo de funcionamiento de refinería k
    min_porcentaje  /0.2/                                        #porcentaje mínimo de cada suministrador (restricción 7)
    max_porcentaje  /0.6/                                        #porcentaje máximo de cada suministrador (restricción 7);
    
    
positive variables
    barriles_ref; #variable auxiliar para recoger la suma de todos los barriles enviados a refinerías
    
binary variables
    delta1(k)      #Abrir la refinería k y mantenerla operativa
    delta2(k,i)    #Refineria k sirve al mercado i
    delta3(k,l,i)  #Refineria k sirve al mercado i el producto l
    phi            #1 si y solo si Portugal vende 3 productos diferentes en Portugal (penalización)
    sigma(j,k)     #Refinería k recibe del suministrador j
    omega(j)       #Si el suministrador se utiliza o no (1 en caso afirmativo)
;

Scalars     #Parámetros para las variables binarias y las restricciones lógicas
    M_1 /500000/                    #Máximo número de barriles que se pueden comprar
    M_2 /217500000/                 #Máximo número de barriles después de ser multiplicado por el rendimiento
    M_3 /500000/                    #Cuántos barriles se compra a un suministrador
    M_4 /2000000/                   #Total de barriles que se compran
    M_5 /30000000/                  #Es la mayor demanda
    #Las M's son auxiliares para restringir algunas de las variables de decisión, dependiendo de las binarias
    epsilon /0.0001/
    #Parámetro epsilon muy pequeño, para definir algunos mínimos
    penalizacionPortugal /100000/   #Lo que penaliza vender tres productos en Portugal
    total_ref       /2/
    max_mercados    /3/
    min_mercados    /2/
    max_sumin         /3/
    min_sumin         /2/
;
    

equations
    refinerias_operativas
    funcionamiento(j,k)
    max_mercados_atendidos(k)
    min_mercados_atendidos(k)
    mercados_atendidos1(k,i)
    mercados_atendidos2(k,i)
    max_suministradores(k)
    min_suministradores(k)

    max_suministrador_ref(j,k)
    relacion_producto_refineria(k,l,i)
    limite_producto_mercado1(k,l,i)
    limite_producto_mercado2(k,l,i)
    penalizacion_eq
    limite_compra_parte2_1(j)
    limite_compra_parte2_2(j)
    min_compra_suministrador(j)
    max_compra_suministrador(j)
    definir_suma
    obj2;
  
#Función objetivo nuevas (que representa la restricción 4 del enunciado -- costes fijos de funcionamiento)

obj2.. beneficio =e=
    sum((l,i), ingresos(l,i)*sum(k,z(k,l,i)))                                    #Ingresos netos
  - sum(j, x(j)*(precio(j)))                                            #Costes de compra
  - sum((j,k), transporte(j,k)*y(j,k))                                  #Costes de transporte
  - sum((l,k), manipulacion(l,k)*sum(j, rendimiento(j,l)*y(j,k)))       #Costes de manipulacion
  - sum((k), coste_fijo(k)*delta1(k))                                   #Costes fijos de funcionamiento
  - phi*penalizacionPortugal                                            #Penalizacion que puede recibir en Portugal
  ;   

#Restricciones

#Restricción 1
refinerias_operativas..
    sum(k, delta1(k)) =e= 2;
    
funcionamiento(j,k)..
    y(j,k) =l= M_1*delta1(k);
    
#Restricción 2
max_mercados_atendidos(k)..       #Mercados i atendidos por la refineria k son menores o iguales que 3
    sum(i, delta2(k,i)) =l= max_mercados*delta1(k);
    
min_mercados_atendidos(k)..      #Mercados i atendidos por la refinería k son mayores o iguales que 2
    sum(i, delta2(k,i)) =g= min_mercados*delta1(k);
    
mercados_atendidos1(k,i)..
    epsilon*delta2(k,i) =l= sum(l, z(k,l,i));

mercados_atendidos2(k,i)..
    sum(l, z(k,l,i)) =l= delta2(k,i)*M_2;
    
#Restricción 3
max_suministradores(k)..         #Suministradores j comprados por la refineria k son menores o iguales que 3
    sum(j, sigma(j,k)) =l= max_sumin*delta1(k);
    
min_suministradores(k)..         #Suministradores j comprados por la refineria k son mayores o iguales que 2
    sum(j, sigma(j,k)) =g= min_sumin*delta1(k);
    
max_suministrador_ref(j,k)..
    y(j,k) =l= sigma(j,k)*M_3;
    
#Restricción 5
relacion_producto_refineria(k,l,i)..   #Es la implicación: "mandar producto l desde k hasta i" -> "mandar algún producto desde k hasta i"
    delta3(k,l,i) =l= delta2(k,i);
limite_producto_mercado1(k,l,i)..      #Litros mandados a un país por una refinería depende de delta3
    z(k,l,i) =l= M_5*delta3(k,l,i);   
limite_producto_mercado2(k,l,i)..      #Litros mandados a un país por una refinería depende de delta3
    z(k,l,i) =g= max_sumin*delta3(k,l,i);
    
penalizacion_eq..
    sum(l, delta3("R1",l,"Portugal")) =l= 2 + phi;

#Restricción 6
limite_compra_parte2_1(j).. 
    x(j) =g= m1*omega(j) ;     #Barriles vendidos debe ser mayor que m1 = 100000 (se utiliza nuestra variable de decisión)

limite_compra_parte2_2(j).. 
    x(j) =l= m2*omega(j) ;     #Barriles vendidos debe ser menor que m2 = 500000 (se utiliza nuestra variable de decisión)

#Restricción 7  
definir_suma..                 #Variable que recoge el sumatorio (si no, nos salía un error al meter directamente en las restricciones siguientes)
    barriles_ref =e= sum((j,k), y(j,k));
       
    
min_compra_suministrador(j)..  #Controla que a cada suministrador escogido se le sirva un mínimo de un 20% 
    x(j) =g= min_porcentaje * barriles_ref - ((1-omega(j)) * (M_4 * min_porcentaje));
    
max_compra_suministrador(j)..  #Controla que a cada suministrador escogido se le sirva un máximo de un 60%
    x(j) =l= barriles_ref * max_porcentaje;    
    
model modelo_parte2 /limite_compra_parte2_1,
    limite_compra_parte2_2,
    demanda_max,
    flujo_barriles,
    flujo_productos,
    refinerias_operativas,
    funcionamiento,
    min_mercados_atendidos,
    max_mercados_atendidos,
    mercados_atendidos1,
    mercados_atendidos2,
    max_suministradores,
    min_suministradores,
    max_suministrador_ref,
    relacion_producto_refineria,
    limite_producto_mercado1,
    limite_producto_mercado2,
    penalizacion_eq,
    definir_suma,
    min_compra_suministrador,
    max_compra_suministrador,
    obj2/ ;
    
solve modelo_parte2 using mip maximizing beneficio ;
display x.l, y.l, z.l, delta1.l, delta2.l, delta3.l, sigma.l, omega.l, phi.l, beneficio.l ;


* La restriccion 1 no aporta nada al principio
* La restricción 2 aporta bastante. Cantidad de barriles: igual. Total vendido en cada país: igual. Cambia que reparte la cantidad de B comprada en las dos R1, R2, y A y D a R2 (son los menos rentables en R2).
*Es más importante la restricción del máximo quee la otra, ya que ya no puede usar tanto la refinería 1. Si quito la 1, le compra solo un barril (0.17, en verdad) a la refinería 2. ~6097000
* La restricción 3 no cambia nada. Ya se cumplía
* La restricción 4, lo mantiene igual, pero gana casi 2 millones menos
* La restricción 5, también, porque no cambia nada
* La restricción 6, cambia MUCHO. Ganamos 5624738.046. Compra lo mismo de B, pero a A 210317.406. Manda todo de B a R1, salvo 1 barril (así cumple el mín de sum por ref). También un poco de A en R1, posiblemente
*lo mínimo para poder seguir vendiendo parecido. Baja un poco el queroseno que vende. Baja el gasoil vendido a Francia (4861109.222), y la gasolina en Portugal.
* La restricción 7: estrategia parecida, pero le compra menos a B y más a A. Baja un poco en ganancias. Vuelve a vender el máximo queroseno, y el gasoil en Frnacia. Sigue baja la gasolina en Portugal
