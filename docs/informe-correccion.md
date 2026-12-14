# Informe de corrección — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Eduardo Calderon Jaramillo | 2611001 | juan.eduardo.calderon@correounivalle.edu.co |
| Carlos Humberto Gutierrez Mejia | 2059817 | carlos.humberto.gutierrez@correounivalle.edu.co |
| Jesus David Lopez Diaz | 202611029 | jesus.david.lopez@correounivalle.edu.co |

Todo el código citado está copiado de `interprete-txlang.rkt`. Las
afirmaciones sobre resultados se pueden comprobar con
`racket pruebas-txlang.rkt` (112 pruebas) y `racket ejemplos-anexo.rkt`
(los 10 ejemplos del anexo).

---

## 1. Marco formal

### 1.1 Corrección de programas recursivos

Sea $f : A \to B$ una función y $A$ un conjunto definido
recursivamente. Sea $P_f$ un programa recursivo en Racket que
pretende calcular $f$. Decimos que $P_f$ es correcto con respecto a
su especificación si se cumple:

$$
\forall a \in A \,:\, P_f(a) = f(a)
$$

La estrategia de demostración es la **inducción estructural**
sobre $A$:

- **Caso base:** para cada valor básico $a_0 \in A$ se verifica
  $P_f(a_0) = f(a_0)$.
- **Caso inductivo:** asumiendo la **hipótesis de inducción**
  $P_f(a') = f(a')$ para las subestructuras $a'$ que forman $a$, se
  demuestra $P_f(a) = f(a)$.

### 1.2 Corrección de programas iterativos

Para un programa iterativo se formalizan:

- Un estado $s$ con componentes relevantes.
- Un estado inicial $s_0$.
- Un estado final reconocido por un predicado $\text{es-final?}(s)$.
- Una **invariante** $\text{Inv}(s)$ que se mantiene entre pasos.
- Una transformación $\text{transformar}(s)$.

La corrección se argumenta demostrando:

1. $\text{Inv}(s_0)$ se cumple al inicio.
2. $\text{Inv}(s) \,\land\, \lnot\text{es-final?}(s)\Rightarrow
   \text{Inv}(\text{transformar}(s))$.
3. $\text{Inv}(s) \,\land\, \text{es-final?}(s)\Rightarrow
   \text{respuesta}(s) = f(\text{entrada})$.
4. El proceso termina (argumentar una función de cota estrictamente
   decreciente sobre $\mathbb{N}$).

### 1.3 Notación del almacén

El almacén es una sucesión finita de valores $\sigma = \langle v_0, \ldots, v_{k-1} \rangle$,
con $\lvert\sigma\rvert = k$ y $\sigma(\ell) = v_\ell$ para $0 \le \ell < k$. Además:

- $\sigma[\ell \mapsto v]$ es igual a $\sigma$ salvo en la posición $\ell$, que vale $v$.
- $\sigma \cdot v$ agrega $v$ al final.
- $\sigma\restriction_n$ son las primeras $n$ posiciones de $\sigma$.

Una transacción abierta es un par $T = (n, R)$: $n$ es el tamaño del almacén
al abrirla y $R$ es su registro, una lista de pares $(\ell, v)$ con la
escritura más reciente primero. $\text{dom}(R)$ es el conjunto de posiciones
que aparecen en $R$.

---

## 2. Funciones analizadas

### 2.1 Corrección de `apply-env`

**Especificación.**

- **Tipo:** `apply-env : ambiente × símbolo -> valor`
- **Pre-condición:** $\text{Pre}(\rho, x) \equiv \rho$ es un ambiente
  construido con `ambiente-vacio`, `ambiente-extendido` o `ambiente-recursivo`,
  y en cada `ambiente-extendido` las listas `ids` y `vals` tienen el mismo largo.
- **Post-condición:** $r = \rho(x)$, donde $\rho(x)$ es el valor de la
  ligadura de $x$ **más interna** de $\rho$. Si $x$ no está ligado, el
  programa termina con el error `No se encuentra la variable x`. En un
  `ambiente-recursivo`, $\rho(f_i)$ es la clausura
  $\langle \mathit{params}_i, \mathit{cuerpo}_i, \rho \rangle$, cuyo ambiente es
  el mismo $\rho$.

**Código.**

```racket
(define posicion-de
  (lambda (id ids)
    (letrec ((buscar (lambda (lst i)
                       (cond ((null? lst) #f)
                             ((eqv? (car lst) id) i)
                             (else (buscar (cdr lst) (+ i 1)))))))
      (buscar ids 0))))

(define elemento-en
  (lambda (lst i)
    (if (= i 0)
        (car lst)
        (elemento-en (cdr lst) (- i 1)))))

(define apply-env
  (lambda (amb id)
    (cases ambiente amb
      (ambiente-vacio ()
        (eopl:error 'apply-env "No se encuentra la variable ~s" id))
      (ambiente-extendido (ids vals amb-ext)
        (let ((pos (posicion-de id ids)))
          (if pos
              (elemento-en vals pos)
              (apply-env amb-ext id))))
      (ambiente-recursivo (nombres lista-params cuerpos amb-ext)
        (let ((pos (posicion-de id nombres)))
          (if pos
              (valor-clausura (elemento-en lista-params pos)
                              (elemento-en cuerpos pos)
                              amb)
              (apply-env amb-ext id)))))))
```

**Estrategia de demostración:** inducción estructural sobre el ambiente.

**Demostración.**

- **Caso base** ($\rho = \text{ambiente-vacio}$): ninguna variable está
  ligada, y el programa llama a `eopl:error` con el mensaje de la
  especificación.
- **Caso inductivo** ($\rho = \text{ambiente-extendido}(ids, vals, \rho')$).
  Se asume la hipótesis $\text{apply-env}(\rho', x) = \rho'(x)$.
  - Si $x \in ids$, `posicion-de` devuelve el **primer** índice $i$ con
    $ids_i = x$ (recorre la lista desde 0 y se detiene en la primera
    coincidencia), y `elemento-en` devuelve $vals_i$. Esa es la ligadura más
    interna, porque $\rho$ extiende a $\rho'$.
  - Si $x \notin ids$, `posicion-de` devuelve `#f` y el resultado es
    $\text{apply-env}(\rho', x) = \rho'(x) = \rho(x)$ por la hipótesis.
- **Caso inductivo** ($\rho = \text{ambiente-recursivo}(fs, ps, cs, \rho')$):
  si $x = f_i$, el resultado es
  `(valor-clausura` $p_i$ $c_i$ `amb)`, donde `amb` es el propio $\rho$. Eso
  coincide con la especificación. Si no, el argumento es el del caso
  anterior.
- **Terminación.** Cada llamada recursiva se hace sobre $\rho'$, un
  subtérmino estricto de $\rho$. La altura de la cadena de ambientes decrece
  y está acotada por 0, que corresponde a `ambiente-vacio`. `posicion-de` y
  `elemento-en` recorren listas finitas que decrecen en cada paso.

**Conclusión:** `apply-env` es correcta respecto a su especificación. En
particular, la ligadura más reciente tapa a las anteriores (sección 3.1).

---

### 2.2 Corrección de `eval-if`

**Especificación.**

- **Tipo:** `eval-if : lista de expresion × lista de expresion × expresion × ambiente -> valor`
- **Pre-condición:** `pruebas` y `ramas` tienen el mismo largo $k \ge 0$. La
  primera pareja corresponde al `if` y las siguientes a los `elif`.
- **Post-condición:** sea $j$ el menor índice tal que la prueba $j$
  evalúa a `true`, habiendo evaluado las pruebas $0..j-1$ a `false`. El
  resultado es el valor de la rama $j$. Si no existe tal $j$, el resultado
  es el valor de `sino`. Si alguna prueba que se alcanza a evaluar no es
  booleana, el programa termina con `eopl:error` ("se esperaba un booleano")
  **en ese caso y solo en ese caso**.

**Código.**

```racket
(define booleano-de
  (lambda (v quien)
    (cases valor v
      (valor-booleano (b) b)
      (else (eopl:error quien "se esperaba un booleano y llego ~a"
                        (valor->texto v))))))

(define eval-if
  (lambda (pruebas ramas sino amb)
    (if (null? pruebas)
        (value-of sino amb)
        (if (booleano-de (value-of (car pruebas) amb) 'if)
            (value-of (car ramas) amb)
            (eval-if (cdr pruebas) (cdr ramas) sino amb)))))
```

**Estrategia de demostración:** inducción sobre $k$, el largo de `pruebas`.

**Demostración.**

- **Caso base** ($k = 0$): `(null? pruebas)` es verdadero y el resultado es
  `(value-of sino amb)`. No se evaluó ninguna prueba, así que no hay error
  posible. Coincide con la especificación.
- **Caso inductivo** ($k > 0$): se evalúa la primera prueba a $v$.
  `booleano-de` aborta si y solo si $v$ no es `valor-booleano`.
  - Si $v$ es `true`, se devuelve la primera rama ($j = 0$).
  - Si $v$ es `false`, la llamada recursiva recibe $k - 1$ pruebas. Por
    hipótesis de inducción, esa llamada cumple la especificación sobre el
    resto, y los índices se desplazan en uno.
  - Solo se evalúa la rama elegida: las demás no se tocan, y eso importa
    cuando tienen efectos.
- **Terminación.** $k$ decrece en cada llamada.

**Conclusión:** `eval-if` es correcta, y el error se reporta exactamente
cuando una prueba alcanzada no es booleana. El chequeador de tipos lo
impide de antemano (regla de `if`, sección 4.6), pero el intérprete no
depende de él.

---

### 2.3 Corrección de `eval-while`

**Especificación.**

- **Tipo:** `eval-while : expresion × expresion × ambiente -> valor`
- **Post-condición:** si la ejecución termina, el resultado es `unit` y la
  última evaluación de la prueba dio `false`. Si alguna evaluación de la
  prueba no es booleana, termina con `eopl:error`.

**Código.**

```racket
(define eval-while
  (lambda (prueba cuerpo amb)
    (if (booleano-de (value-of prueba amb) 'while)
        (begin
          (value-of cuerpo amb)
          (eval-while prueba cuerpo amb))
        (valor-unit))))
```

**Estrategia de demostración:** es un proceso iterativo, porque la llamada
recursiva está en posición de cola.

- **Estado:** $s = (\sigma, i)$, el almacén y el número de vueltas $i$.
  El ambiente no cambia, porque `amb` es el mismo en todas las llamadas.
- **Invariante:** $\text{Inv}(s) \equiv$ las $i$ evaluaciones previas de la
  prueba dieron `true`, y cada una fue seguida de una evaluación del cuerpo.
- **Estado final:** la prueba evalúa a `false`.

**Demostración.**

1. $\text{Inv}(s_0)$ con $i = 0$ es trivialmente cierta.
2. Si la prueba da `true`, se evalúa el cuerpo y se pasa a
   $(\sigma', i+1)$. El invariante se mantiene.
3. Si la prueba da `false`, se devuelve `(valor-unit)`, que es lo que pide
   la especificación.

**Terminación.** No es demostrable en general: `while true do unit end` no
termina, y eso es lo esperado de un `while`. Termina cuando el programa
TxLang-UV define una cota $c(\sigma) \in \mathbb{N}$ que el cuerpo hace
decrecer y que vuelve falsa la prueba al llegar a su mínimo. En el
ejemplo 10 del anexo, $c(\sigma) = \sigma(\textit{pedido})$ baja en 1 en cada
vuelta. Como la recursión es de cola, Racket no hace crecer la pila con el
número de vueltas.

**Conclusión:** `eval-while` es parcialmente correcta. Si termina, devuelve
`unit` tras una prueba falsa.

---

### 2.4 Corrección de `operar-dos` y `aplicar-primitiva`

**Especificación.**

- **Tipo:** `aplicar-primitiva : símbolo × lista de valor -> valor`
- **Pre-condición:** ninguna. La función se defiende de todo.
- **Post-condición:** si la lista tiene exactamente `(aridad-primitiva op)`
  valores y son de las clases que la primitiva exige, el resultado es la
  operación matemática. Por ejemplo, para `/` entre enteros es
  $\operatorname{trunc}(a / b)$, con $b \neq 0$. En cualquier otro caso el
  programa termina con `eopl:error`.

**Código.**

```racket
(define aridad-primitiva
  (lambda (op)
    (if (memv op primitivas-unarias) 1 2)))

(define verificar-aridad
  (lambda (op args)
    (if (= (length args) (aridad-primitiva op))
        #t
        (eopl:error op "requiere ~s operando(s) y llegaron ~s"
                    (aridad-primitiva op) (length args)))))

(define operar-dos
  (lambda (op clase a b)
    (cond ((eqv? op '+) (+ a b))
          ((eqv? op '-) (- a b))
          ((eqv? op '*) (* a b))
          ((eqv? op '/)
           (cond ((= b 0) (eopl:error '/ "Division por cero"))
                 ((eqv? clase 'entero) (quotient a b))
                 (else (/ a b))))
          (else ; %
           (cond ((not (eqv? clase 'entero))
                  (eopl:error '% "% solo acepta enteros"))
                 ((= b 0) (eopl:error '% "Division por cero"))
                 (else (remainder a b)))))))

(define operar-aritmetica
  (lambda (op a b)
    (let ((clase (misma-clase op a b)))
      (construir-numero clase
                        (operar-dos op clase (numero-crudo a) (numero-crudo b))))))

(define aplicar-primitiva
  (lambda (op args)
    (begin
      (verificar-aridad op args)
      (cond ((memv op '(+ - * / %)) (operar-aritmetica op (car args) (cadr args)))
            ((memv op '(> < >= <=)) (comparar-numeros op (car args) (cadr args)))
            ((memv op '(== !=)) (comparar-igualdad op (car args) (cadr args)))
            ((memv op '(and or)) (operar-booleana op (car args) (cadr args)))
            ((eqv? op 'not) (valor-booleano (not (booleano-de (car args) 'not))))
            ((eqv? op 'concat)
             (valor-cadena (string-append (cadena-de (car args) 'concat)
                                          (cadena-de (cadr args) 'concat))))
            ((eqv? op 'length)
             (valor-entero (string-length (cadena-de (car args) 'length))))
            ((eqv? op 'to-string) (valor-cadena (valor->texto (car args))))
            ((eqv? op 'to-number) (texto->numero (cadena-de (car args) 'to-number)))
            ((eqv? op 'print) (imprimir (car args)))
            (else (eopl:error 'aplicar-primitiva "primitiva desconocida ~s" op))))))
```

**Estrategia de demostración:** análisis de casos. No hay recursión.

**Demostración.**

- **Aridad.** `verificar-aridad` compara el largo de `args` con
  `aridad-primitiva`, que vale 1 para `not`, `length`, `to-string`,
  `to-number` y `print`, y 2 para las demás. Si no coinciden, aborta antes de
  mirar los valores. Después de esa línea `(car args)` y `(cadr args)`
  existen siempre.
- **Aritméticas.** `misma-clase` aborta si los dos operandos no son
  números de la misma clase. Con clase entero:
  - `+`, `-` y `*` son las de Racket sobre enteros exactos, sin desborde.
  - `/` con $b = 0$ aborta con "Division por cero". Con $b \neq 0$ usa
    `quotient`, que trunca hacia cero: $7/2 = 3$ y $-7/2 = -3$.
  - `%` usa `remainder`, cuyo signo es el del dividendo.

  Con clase flotante, `/` es la división real y `%` aborta, porque solo
  acepta enteros.
- **Resto de primitivas.** Cada rama extrae los valores con `booleano-de`,
  `cadena-de` o `comparable`, que abortan si la clase no es la esperada, y
  construye el resultado con el constructor de `valor` que corresponde.

**Terminación.** No hay recursión. `string-append`, `string-length` y
`string->number` terminan sobre cadenas finitas.

**Conclusión:** `aplicar-primitiva` es correcta y total: o devuelve el
resultado matemático, o reporta un error con `eopl:error`.

---

### 2.5 Corrección de `almacen-escribir!` y `registrar-escritura!`

**Especificación.** Sea $\sigma$ el almacén y $P$ la pila de transacciones
antes de la llamada.

- **Tipo:** `almacen-escribir! : referencia × valor -> (efecto)`
- **Pre-condición:** ninguna. Si $\ell$ no es una referencia válida, aborta.
- **Post-condición:** el almacén queda $\sigma[\ell \mapsto v]$. Si $P$ no está
  vacía y su tope es $(n, R)$ con $\ell < n$ y $\ell \notin \text{dom}(R)$,
  el tope queda $(n, (\ell, \sigma(\ell)) :: R)$. En cualquier otro caso,
  $P$ no cambia.

**Código.**

```racket
(define almacen-escribir!
  (lambda (ref v)
    (if (referencia-valida? ref)
        (begin
          (registrar-escritura! ref)
          (set! the-almacen (reemplazar-en the-almacen ref v)))
        (eopl:error 'almacen-escribir! "Referencia invalida: ~s" ref))))

(define registrar-escritura!
  (lambda (ref)
    (if (null? pila-transacciones)
        #t
        (cases transaccion (car pila-transacciones)
          (una-transaccion (tamano registro)
            (if (or (>= ref tamano) (assv ref registro))
                #t
                (set! pila-transacciones
                      (cons (una-transaccion
                             tamano
                             (cons (cons ref (list-ref the-almacen ref)) registro))
                            (cdr pila-transacciones)))))))))
```

**Demostración.** Análisis de casos sobre la pila.

- **$P$ vacía:** `registrar-escritura!` devuelve `#t` sin tocar nada. Luego
  `reemplazar-en` construye $\sigma[\ell \mapsto v]$. Esto se prueba por
  inducción sobre $\ell$: con $\ell = 0$ cambia la cabeza; con $\ell > 0$
  conserva la cabeza y reemplaza en la cola la posición $\ell - 1$.
- **Tope $(n, R)$ con $\ell \ge n$ o $\ell \in \text{dom}(R)$:** no se
  anota nada (`assv` busca $\ell$ en $R$).
- **Tope $(n, R)$ con $\ell < n$ y $\ell \notin \text{dom}(R)$:** se
  reemplaza el tope por $(n, (\ell, \sigma(\ell)) :: R)$. El valor anotado se
  lee **antes** de escribir, así que es $\sigma(\ell)$ y no $v$.

**Terminación.** `assv`, `list-ref` y `reemplazar-en` recorren listas
finitas.

**Conclusión:** la función cumple su especificación. Las secciones 3.3 y 3.4
usan este resultado.

---

### 2.6 Corrección de `almacen-revertir-transaccion!`

**Especificación.**

- **Tipo:** `almacen-revertir-transaccion! : -> (efecto)`
- **Pre-condición:** la pila no está vacía. Si lo está, aborta con
  "no hay ninguna transaccion abierta".
- **Post-condición:** con tope $(n, R)$ y almacén $\sigma$, el almacén queda
  $\text{rest}(\sigma, R)\restriction_n$ y el tope sale de la pila, donde
  $\text{rest}(\sigma, [\,]) = \sigma$ y
  $\text{rest}(\sigma, (\ell, v) :: R') = \text{rest}(\sigma[\ell \mapsto v], R')$.

**Código.**

```racket
(define almacen-revertir-transaccion!
  (lambda ()
    (cases transaccion (transaccion-actual 'revertir)
      (una-transaccion (tamano registro)
        (begin
          (restaurar! registro)
          (set! the-almacen (primeros the-almacen tamano))
          (set! pila-transacciones (cdr pila-transacciones)))))))

(define restaurar!
  (lambda (registro)
    (if (null? registro)
        #t
        (begin
          (set! the-almacen (reemplazar-en the-almacen
                                           (car (car registro))
                                           (cdr (car registro))))
          (restaurar! (cdr registro))))))

(define primeros
  (lambda (lst n)
    (if (= n 0)
        '()
        (cons (car lst) (primeros (cdr lst) (- n 1))))))
```

**Estrategia de demostración:** inducción sobre el largo de $R$ para
`restaurar!`, e inducción sobre $n$ para `primeros`.

**Demostración.**

- `restaurar!`, **caso base** ($R = [\,]$): no cambia el almacén, y
  $\text{rest}(\sigma, [\,]) = \sigma$.
- `restaurar!`, **caso inductivo** ($R = (\ell, v) :: R'$): escribe
  $\sigma[\ell \mapsto v]$ directamente en `the-almacen`, sin pasar por
  `registrar-escritura!`, y sigue con $R'$. Por hipótesis de inducción, el
  resultado es $\text{rest}(\sigma[\ell \mapsto v], R')$, que es la
  definición de $\text{rest}(\sigma, R)$. Como $R$ tiene la escritura más
  reciente primero, la restauración va en **orden inverso** al de las
  escrituras.
- `primeros`: con $n = 0$ devuelve la lista vacía; con $n > 0$, la cabeza
  seguida de los primeros $n - 1$ de la cola. Requiere
  $\lvert\sigma\rvert \ge n$, lo que garantiza el invariante (I3) de la
  sección 3.4.
- **Terminación.** $R$ y $n$ decrecen en cada llamada.

**Conclusión:** la función cumple su especificación. La sección 3.4 muestra
que ese resultado es exactamente el almacén de entrada al bloque.

---

### 2.7 Corrección de `almacen-confirmar-transaccion!` y `heredables`

**Especificación.**

- **Pre-condición:** la pila no está vacía.
- **Post-condición:** sea $(n', R_h)$ la transacción hija (el tope). Se saca de
  la pila y el almacén no cambia. Si queda una padre $(n, R)$, esta pasa a
  ser $(n, H \mathbin{+\!\!+} R)$, donde $H$ son los pares $(\ell, v)$ de
  $R_h$, en el mismo orden, con $\ell < n$ y $\ell \notin \text{dom}(R)$.

**Código.**

```racket
(define almacen-confirmar-transaccion!
  (lambda ()
    (cases transaccion (transaccion-actual 'confirmar)
      (una-transaccion (tamano-hija registro-hija)
        (begin
          (set! pila-transacciones (cdr pila-transacciones))
          (if (null? pila-transacciones)
              #t
              (cases transaccion (car pila-transacciones)
                (una-transaccion (tamano registro)
                  (set! pila-transacciones
                        (cons (una-transaccion
                               tamano
                               (append (heredables registro-hija tamano registro)
                                       registro))
                              (cdr pila-transacciones)))))))))))

(define heredables
  (lambda (registro-hija tamano-padre registro-padre)
    (cond ((null? registro-hija) '())
          ((or (>= (car (car registro-hija)) tamano-padre)
               (assv (car (car registro-hija)) registro-padre))
           (heredables (cdr registro-hija) tamano-padre registro-padre))
          (else (cons (car registro-hija)
                      (heredables (cdr registro-hija) tamano-padre registro-padre))))))
```

**Demostración.**

- `heredables`, por inducción sobre $R_h$. Con $R_h = [\,]$ devuelve
  $[\,]$. Con $R_h = (\ell, v) :: R'$, conserva el par exactamente cuando
  $\ell < n$ y $\ell \notin \text{dom}(R)$, y sigue con $R'$ por la hipótesis
  de inducción. El orden se conserva.
- `almacen-confirmar-transaccion!` no escribe en `the-almacen`. Las
  escrituras de la hija ya están ahí y quedan.
- **Por qué se descartan los demás pares.** Un par con $\ell \ge n$ es de una
  celda creada dentro de la padre: si la padre aborta, el corte
  $\restriction_n$ la elimina, así que no hace falta anotarla. Un par con
  $\ell \in \text{dom}(R)$ es redundante: la padre ya guarda el valor de esa
  celda al entrar a **ella**, que es el que hay que restaurar si aborta.
- **Terminación.** $R_h$ decrece.

---

### 2.8 Corrección de `eval-atomic` y `eval-abort`

**Especificación.** Sea $\sigma_0$ el almacén al entrar al bloque
`atomic cuerpo onfail (m) manejador end`.

- **Post-condición:**
  1. Si el cuerpo termina con el valor $v$ sin abortar, el bloque vale $v$, las
     escrituras quedan, y la transacción se confirma (sección 2.7).
  2. Si durante el cuerpo se evalúa `abort(E)` y no lo atrapa un `atomic`
     más interno, el almacén vuelve a $\sigma_0$ (sección 3.4) y el bloque vale
     $\text{value-of}(\textit{manejador}, [m = \textit{mensaje}]\rho)$. El
     manejador corre fuera de la transacción del bloque.
  3. `abort(E)` fuera de todo `atomic` termina con `eopl:error`.

**Código.**

```racket
(define-datatype resultado-atomic resultado-atomic?
  (termino (v valor?))
  (aborto (mensaje string?)))

(define eval-atomic
  (lambda (cuerpo var manejador amb)
    (let ((r (call-with-current-continuation
              (lambda (salir)
                (begin
                  (almacen-abrir-transaccion!)
                  (set! pila-salidas (cons salir pila-salidas))
                  (termino (value-of cuerpo amb)))))))
      (begin
        (set! pila-salidas (cdr pila-salidas))
        (cases resultado-atomic r
          (termino (v)
            (begin
              (almacen-confirmar-transaccion!)
              v))
          (aborto (mensaje)
            (begin
              (almacen-revertir-transaccion!)
              (value-of manejador
                        (ambiente-extendido (list var)
                                            (list (valor-cadena mensaje))
                                            amb)))))))))

(define eval-abort
  (lambda (e amb)
    (let ((mensaje (cadena-de (value-of e amb) 'abort)))
      (if (null? pila-salidas)
          (eopl:error 'abort "abort fuera de un bloque atomic: ~a" mensaje)
          ((car pila-salidas) (aborto mensaje))))))
```

**Invariante de las pilas.** En todo momento en que se evalúa código del
programa, `pila-salidas` y `pila-transacciones` tienen el mismo largo, y el
elemento $i$ de cada una corresponde al mismo bloque `atomic`.

- Al inicio las dos están vacías (`interpretar` llama a
  `inicializar-almacen!` e `inicializar-salidas!`).
- `eval-atomic` agrega una transacción y una salida, en ese orden, antes de
  evaluar el cuerpo. Después de que `call-with-current-continuation`
  devuelve, por cualquiera de los dos caminos, saca la salida y confirma o
  revierte la transacción, que sacan el tope de la otra pila.
- Cualquier `atomic` más interno que se haya abierto durante el cuerpo ya
  sacó sus dos elementos al terminar. Por eso, cuando `abort` invoca
  `(car pila-salidas)`, los dos topes son del bloque al que se salta.

**Demostración de la post-condición** (análisis de casos sobre el valor $r$
que entrega la continuación):

- $r = \text{termino}(v)$: el cuerpo devolvió $v$ normalmente.
  `almacen-confirmar-transaccion!` saca la transacción y el bloque vale $v$.
  Es el caso 1.
- $r = \text{aborto}(\textit{mensaje})$: alguna evaluación dentro del cuerpo
  llamó a `eval-abort`. Por el invariante de las pilas, `(car pila-salidas)`
  es la salida de este bloque. Invocarla descarta todo el cálculo pendiente
  del cuerpo y hace que `call-with-current-continuation` devuelva
  $r$. Se saca la salida, se revierte la transacción del tope, que es la de
  este bloque, y se evalúa el manejador en $[m = \textit{mensaje}]\rho$, ya
  con este bloque fuera de las dos pilas. Si el manejador aborta,
  `(car pila-salidas)` es la salida del bloque padre. Es el caso 2.
- `eval-abort` con `pila-salidas` vacía llama a `eopl:error`. Es el caso 3.

**Terminación.** `eval-atomic` termina si la evaluación del cuerpo y la del
manejador terminan. La continuación se invoca a lo sumo una vez por bloque,
y siempre hacia afuera: solo se salta a bloques que siguen abiertos, nunca
se reingresa a uno que ya terminó.

---

### 2.9 Corrección de `tipos-iguales?` y `unir-tipos`

**Especificación.**

- **Tipo:** `tipos-iguales? : tipo × tipo -> bool`
- **Post-condición:** `#t` si y solo si los dos tipos tienen la misma
  estructura, considerando que $\bot$ (`sin-retorno`) es igual a cualquier
  tipo en cualquier posición.

**Código.**

```racket
(define sin-retorno?
  (lambda (t)
    (cases tipo t
      (named-type (n) (eqv? n '<sin-retorno>))
      (else #f))))

(define tipos-iguales?
  (lambda (t1 t2)
    (cond ((or (sin-retorno? t1) (sin-retorno? t2)) #t)
          ((not (eqv? (etiqueta-tipo t1) (etiqueta-tipo t2))) #f)
          (else
           (cases tipo t1
             (ref-type (i1)
               (cases tipo t2
                 (ref-type (i2) (tipos-iguales? i1 i2))
                 (else #f)))
             (proc-type (args1 res1)
               (cases tipo t2
                 (proc-type (args2 res2)
                   (and (= (length args1) (length args2))
                        (listas-de-tipos-iguales? args1 args2)
                        (tipos-iguales? res1 res2)))
                 (else #f)))
             (named-type (n1)
               (cases tipo t2
                 (named-type (n2) (eqv? n1 n2))
                 (else #f)))
             (else #t))))))

(define listas-de-tipos-iguales?
  (lambda (ts1 ts2)
    (cond ((null? ts1) (null? ts2))
          ((null? ts2) #f)
          (else (and (tipos-iguales? (car ts1) (car ts2))
                     (listas-de-tipos-iguales? (cdr ts1) (cdr ts2)))))))

(define unir-tipos
  (lambda (t1 t2 quien)
    (cond ((sin-retorno? t1) t2)
          ((sin-retorno? t2) t1)
          (else (begin (exigir-tipo t1 t2 quien) t1)))))
```

**Estrategia:** inducción estructural sobre $t_1$.

- **Caso base** ($t_1$ atómico: `int`, `float`, `bool`, `string`, `char` o
  `unit`): si alguno es $\bot$, `#t`. Si no, `etiqueta-tipo` compara las
  clases, y para tipos atómicos la clase es el tipo. El `else` final devuelve
  `#t` cuando las etiquetas coinciden.
- **`named-type`:** se comparan los nombres con `eqv?`. Dos registros son
  iguales solo si tienen el mismo nombre (igualdad nominal).
- **`ref-type`:** iguales si $t_2$ también es `ref-type` y, por hipótesis de
  inducción, los contenidos son iguales.
- **`proc-type`:** misma cantidad de argumentos, argumentos iguales uno a uno
  (por inducción sobre la lista y por la hipótesis sobre cada argumento) y
  resultados iguales.
- **Terminación.** Cada llamada baja a un subárbol del tipo.

`unir-tipos` devuelve el tipo común de dos ramas. Si una es $\bot$ devuelve
la otra, porque esa rama nunca entrega un valor. Si no, exige que sean
iguales y devuelve la primera.

---

## 3. Propiedades adicionales

### 3.1 Sombreado de ligaduras (`apply-env`)

**Propiedad.** Para todo ambiente $\rho$ y todo $x$:
$\text{apply-env}(\text{ambiente-extendido}([x], [v], \rho), x) = v$, aunque
$x$ esté ligado en $\rho$.

**Demostración.** `posicion-de` encuentra $x$ en la posición 0 de `ids`, y
`elemento-en` devuelve $v$ sin consultar $\rho$ (sección 2.1). Si en una
misma costilla un identificador se repitiera, ganaría la primera aparición,
pero el chequeador rechaza ese caso con "el identificador x aparece dos
veces".

### 3.2 Las ligaduras de un mismo `let` no se ven entre sí

**Propiedad.** En `let x1 = e1, ..., xn = en in cuerpo end`, evaluado en
$\rho$, cada $e_i$ se evalúa en $\rho$, no en un ambiente que contenga
$x_1, \ldots, x_{i-1}$.

**Demostración.** `eval-let` llama a `(evaluar-lista exps amb)` con el
mismo `amb` para todas las expresiones, y solo después construye
`(ambiente-extendido ids vals amb)` para el cuerpo:

```racket
(define evaluar-lista
  (lambda (exps amb)
    (if (null? exps)
        '()
        (let ((v (value-of (car exps) amb)))
          (cons v (evaluar-lista (cdr exps) amb))))))

(define eval-let
  (lambda (ids exps cuerpo amb)
    (let ((vals (evaluar-lista exps amb)))
      (value-of cuerpo (ambiente-extendido ids vals amb)))))
```

`evaluar-lista` evalúa de izquierda a derecha, porque la recursión espera el
`let` interno antes de seguir. Así los efectos sobre el almacén y la consola
salen en el orden del texto. Una prueba de `pruebas-txlang.rkt` lo confirma:
`let x = 1 in let x = 10, y = x in +(x, y) end end` vale 11 y no 20.

### 3.3 Invariante del almacén

**Propiedad.** Si $\sigma'$ es el almacén después de `almacen-escribir!`
$(\ell, v)$ sobre $\sigma$, entonces $\sigma'(\ell) = v$,
$\sigma'(\ell') = \sigma(\ell')$ para todo $\ell' \neq \ell$, y
$\lvert\sigma'\rvert = \lvert\sigma\rvert$. Fuera de las transacciones, la
única operación que cambia el largo del almacén es `almacen-reservar!`, que
devuelve $\lvert\sigma\rvert$ y deja $\sigma \cdot v$. Así las referencias que
ya existían siguen siendo válidas.

**Demostración.** Es la post-condición de la sección 2.5 con
$\sigma' = \sigma[\ell \mapsto v]$. `almacen-reservar!` devuelve
`(length the-almacen)` **antes** de agregar, que es la posición de la celda
nueva. Dentro de una transacción, además, `almacen-revertir-transaccion!`
acorta el almacén, pero solo hasta $n \ge$ el tamaño que había al abrir.

### 3.4 Invariante de la transacción

**Teorema.** Sea $\sigma_0$ el almacén al entrar a un bloque `atomic` y
$\sigma$ el almacén en el momento en que ese bloque aborta. Entonces, después
de `almacen-revertir-transaccion!`, el almacén es exactamente $\sigma_0$.

La demostración usa un invariante sobre la transacción $T = (n, R)$ del
bloque, abierta sobre $\sigma_0$ (con $n = \lvert\sigma_0\rvert$), mientras
$T$ esté en el tope de la pila:

- **(I1)** Para todo $(\ell, v) \in R$: $\ell < n$ y $v = \sigma_0(\ell)$. Además,
  ninguna posición aparece dos veces en $R$.
- **(I2)** Para todo $\ell < n$ con $\ell \notin \text{dom}(R)$:
  $\sigma(\ell) = \sigma_0(\ell)$.
- **(I3)** $\lvert\sigma\rvert \ge n$.

**Lema A (el invariante implica el teorema).** Si (I1), (I2) e (I3) valen
para $\sigma$, entonces $\text{rest}(\sigma, R)\restriction_n = \sigma_0$.

*Demostración.* Sea $\sigma^* = \text{rest}(\sigma, R)$. Como las posiciones
de $R$ son distintas (I1), cada $\ell \in \text{dom}(R)$ se escribe una sola
vez durante la restauración, con el valor $\sigma_0(\ell)$, así que
$\sigma^*(\ell) = \sigma_0(\ell)$. Para $\ell < n$ con
$\ell \notin \text{dom}(R)$, la restauración no toca $\ell$ y, por (I2),
$\sigma^*(\ell) = \sigma(\ell) = \sigma_0(\ell)$. Por (I3), cortar a $n$
posiciones está definido y da una sucesión de largo $n = \lvert\sigma_0\rvert$
que coincide con $\sigma_0$ en todas las posiciones. Las celdas creadas
adentro, en posiciones $\ge n$, desaparecen. $\square$

**Lema B (las operaciones conservan el invariante).** Por inducción sobre el
número de operaciones sobre el almacén que hace el cuerpo del bloque.
Cuentan las escrituras, las reservas y cada bloque `atomic` hijo completo.

- **Caso base** (cero operaciones; recién abierta): $R = [\,]$ y
  $\sigma = \sigma_0$. (I1) vale porque no hay pares, (I2) porque
  $\sigma = \sigma_0$, e (I3) porque $\lvert\sigma\rvert = n$.
- **Caso inductivo.** Vale el invariante para $\sigma$, y la operación siguiente
  es una de estas:
  - **Reserva.** Agrega al final, en la posición $\lvert\sigma\rvert \ge n$.
    No cambia ninguna posición $< n$ ni $R$, y el largo crece. Las tres
    propiedades siguen valiendo.
  - **Escritura** en $\ell$ (sección 2.5):
    - Si $\ell \ge n$, no cambia ninguna posición $< n$ ni $R$.
    - Si $\ell < n$ y $\ell \in \text{dom}(R)$, (I2) no habla de $\ell$ y
      (I1) no cambia.
    - Si $\ell < n$ y $\ell \notin \text{dom}(R)$, primero se anota
      $(\ell, \sigma(\ell))$. Por (I2), $\sigma(\ell) = \sigma_0(\ell)$, así que
      (I1) sigue valiendo y $\ell$ no estaba repetido. Después de escribir,
      $\ell \in \text{dom}(R)$ y (I2) ya no habla de $\ell$.

    Esta es la razón por la que basta anotar la **primera** escritura de cada
    celda: en ese momento la celda todavía tiene su valor de entrada.
  - **Un bloque hijo completo.** Sea $\sigma_1$ el almacén al abrir la hija,
    con el invariante de la padre valiendo para $\sigma_1$ por hipótesis de
    inducción. La hija es $(n', R_h)$ con $n' = \lvert\sigma_1\rvert \ge n$.
    Por el mismo lema B aplicado a la hija (inducción sobre la profundidad de
    anidamiento), el invariante de la hija vale respecto de $\sigma_1$ hasta
    que termina. Mientras la hija está abierta, $R$ no cambia, porque las
    escrituras solo anotan en el tope.
    - *La hija aborta.* Por el lema A aplicado a la hija, el almacén vuelve a
      $\sigma_1$, y el invariante de la padre valía para $\sigma_1$.
    - *La hija confirma.* La padre pasa a $R' = H \mathbin{+\!\!+} R$
      (sección 2.7).
      - (I1): un par $(\ell, v) \in H$ cumple $\ell < n$ y
        $\ell \notin \text{dom}(R)$. Por (I1) de la hija, $v = \sigma_1(\ell)$.
        Por (I2) de la padre en $\sigma_1$, $\sigma_1(\ell) = \sigma_0(\ell)$.
        Luego $v = \sigma_0(\ell)$, y no hay repetidos.
      - (I2): sea $\ell < n$ con $\ell \notin \text{dom}(R')$. Entonces
        $\ell \notin \text{dom}(R)$, y tampoco está en $\text{dom}(R_h)$,
        porque si estuviera se habría heredado. Como $\ell < n \le n'$, por
        (I2) de la hija $\sigma(\ell) = \sigma_1(\ell)$, y por (I2) de la padre
        $\sigma_1(\ell) = \sigma_0(\ell)$.
      - (I3): $\lvert\sigma\rvert \ge n' \ge n$.
  - Lo que hace el **manejador** de la hija (si abortó) corre ya dentro de la
    padre, así que sus operaciones son de las que ya se cubrieron.

**Demostración del teorema.** Cuando el bloque aborta, su transacción está en
el tope (invariante de las pilas, sección 2.8). Por el lema B, (I1)–(I3)
valen. Por la sección 2.6, revertir deja $\text{rest}(\sigma, R)\restriction_n$,
que por el lema A es $\sigma_0$. $\blacksquare$

**Consecuencias.**

- *Las lecturas ven lo tentativo.* `deref` lee `the-almacen`, donde las
  escrituras ya están, y la reversión ocurre solo al final.
- *Ninguna referencia válida apunta a una celda descartada.* Una referencia
  creada dentro del bloque solo podría sobrevivir si se guardó en una celda
  anterior (esa escritura se revierte), si es el valor del bloque (al abortar,
  el valor es el del manejador) o si es el mensaje (`abort` solo acepta
  cadenas). Además, `referencia-valida?` rechazaría cualquier posición fuera
  del almacén.
- *La salida no se revierte.* `print` escribe en la consola con
  `eopl:printf`, que no pasa por el almacén. El ejemplo 8 del anexo imprime
  `42` dentro del bloque y `0` después de revertir.

### 3.5 Paso por referencia

**Propiedad.** Si un procedimiento recibe una referencia, el parámetro queda
ligado a **la misma** referencia del argumento. Una escritura dentro del
procedimiento se observa fuera.

**Demostración.** `eval-apply` evalúa los operandos con `evaluar-lista` y
`aplicar-clausura` liga los parámetros a esos valores con
`ambiente-extendido`. Si el argumento es `valor-referencia` $\ell$, el
parámetro vale exactamente $\ell$ (no se copia la celda). `set r := e`
escribe en $\sigma(\ell)$, y quien llamó lee la misma $\sigma(\ell)$.

Contraste sobre el mismo programa:

```text
// Paso de la referencia: resultado 20
let c = ref(10), dup = proc (r: ref(int)) set r := *(deref(r), 2) end
in begin apply dup(c); deref(c) end end

// Paso del valor: resultado 10; el procedimiento no puede tocar a x
let x = 10, dup = proc (n: int) *(n, 2) end
in begin apply dup(x); x end end
```

En TxLang-UV todo parámetro se pasa **por valor**. Lo que da el efecto de
paso por referencia es que la referencia misma es un valor. En el paso por
referencia de EOPL (CALL-BY-REFERENCE, §4.5.1 en la 3.ª edición), en cambio,
cuando el argumento es una variable el parámetro recibe la *ubicación* de esa
variable, de forma implícita, y `set x = ...` dentro del procedimiento cambia
la variable de quien llama. Aquí eso es imposible, porque un identificador
nunca se reasigna. Para compartir memoria hay que decirlo en el tipo
(`ref(int)`) y en la llamada (pasar `c`, que es una referencia). La ventaja
es que el chequeador ve el aliasing en los tipos.

### 3.6 Valores denotados y valores expresados

En TxLang-UV los valores denotados son los mismos expresados: el ambiente
liga identificadores directamente a valores, y la mutación pasa por las
referencias explícitas. Es el modelo de EXPLICIT-REFS (EOPL, §4.2):
$\textit{DenVal} = \textit{ExpVal}$.

El modelo en que el ambiente liga identificadores a **referencias**
($\textit{DenVal} = \textit{Ref}(\textit{ExpVal})$) es el de IMPLICIT-REFS
(EOPL, §4.3 en la 3.ª edición). Allí toda variable es mutable con `set`, y
`apply-env` devuelve una ubicación que hay que leer con `deref`.

Se eligió el modelo de valores directos porque:

1. Lo pide el enunciado: un identificador nunca se reasigna.
2. El registro de transacciones solo tiene que vigilar el almacén. Con
   referencias implícitas cada variable sería una celda, y cada `let`
   reservaría celdas que la transacción tendría que descartar.
3. El tipo de una variable dice si es mutable: `x : int` nunca cambia y
   `c : ref(int)` apunta a una celda que sí puede cambiar.

### 3.7 Solidez del chequeador de tipos (esquema)

**Concordancia.** Un ambiente de valores $\rho$ concuerda con un ambiente de
tipos $\Gamma$ respecto de un almacén $\sigma$, y se escribe
$\rho \models_\sigma \Gamma$, si tienen los mismos identificadores y para cada
$x$ se cumple $\rho(x) \in [\![\Gamma(x)]\!]_\sigma$, donde:

- $[\![\texttt{int}]\!]$ son los `valor-entero`, y así con `float`, `bool`,
  `string`, `char` y `unit`.
- $[\![\texttt{ref}(T)]\!]_\sigma$ son las referencias $\ell$ válidas con
  $\sigma(\ell) \in [\![T]\!]_\sigma$.
- $[\![(T_1, \ldots, T_n \to T)]\!]_\sigma$ son las clausuras con $n$
  parámetros cuyo cuerpo tiene tipo $T$ en el ambiente de su creación
  extendido con $T_1, \ldots, T_n$.
- $[\![R]\!]$, para un registro $R$, son los `valor-registro` de nombre $R$
  con un valor del tipo declarado en cada campo.

**Enunciado.** Si $\Gamma \vdash e : t$ y $\rho \models_\sigma \Gamma$, entonces
$\text{value-of}(e, \rho)$ cae en uno de estos casos:

1. Devuelve un valor de $[\![t]\!]_{\sigma'}$, donde $\sigma'$ es el almacén
   final, y la concordancia se mantiene en $\sigma'$.
2. Sale por un `abort` hacia un `atomic` que lo encierra.
3. Termina con uno de los errores que los tipos no pueden prevenir: división
   por cero, `to-number` de un texto que no es entero o `abort` fuera de todo
   `atomic`.
4. No termina.

En particular, **nunca** ocurre un error como "no es una referencia", "se
esperaba un booleano" o "no es un procedimiento". Y si $t = \bot$, el caso 1
es imposible: la expresión nunca devuelve normalmente.

**Esquema de la demostración.** Inducción sobre la derivación de
$\Gamma \vdash e : t$ (reglas de la sección 4.6). Algunos casos:

- **`if`.** Por hipótesis, cada prueba evalúa a un `valor-booleano`, así que
  `booleano-de` no aborta. La rama elegida tiene un tipo igual a $t$, o
  $\bot$ y entonces no devuelve.
- **`set`.** El destino evalúa a $\ell$ con $\sigma(\ell) \in [\![T]\!]$ y el
  valor a $v \in [\![T]\!]$. Después de escribir, $\sigma'(\ell) \in [\![T]\!]$,
  así que toda referencia de tipo `ref(T)` sigue apuntando a un valor de
  tipo $T$. La concordancia se mantiene.
- **`atomic`.** Si el cuerpo devuelve, lo hace con tipo $t_c$. Si aborta, el
  almacén vuelve a $\sigma_0$ (teorema 3.4), donde la concordancia valía, y
  el manejador corre con $m : \texttt{string}$. El bloque tiene el tipo unido
  de los dos.
- **`apply`.** El operador evalúa a una clausura con la cantidad correcta de
  parámetros, así que `aplicar-clausura` no aborta por aridad. Los argumentos
  tienen los tipos declarados, y entonces el ambiente del cuerpo concuerda
  con el ambiente de tipos con que se chequeó.

---

## 4. Decisiones de diseño

Esta sección reúne lo que las rúbricas piden documentar y que no es una
demostración.

### 4.1 Ambiente

- **Representación.** Un `define-datatype` con tres variantes. Cada
  `ambiente-extendido` es una *costilla* con dos listas paralelas, `ids` y
  `vals`, porque `let` y la aplicación ligan varios identificadores a la
  vez. Las variantes son `ambiente-vacio`, `ambiente-extendido` y
  `ambiente-recursivo`.
- **Comparación con EOPL.** EOPL presenta dos representaciones del mismo
  TAD: como estructura de datos (la que se usa aquí) y procedimental, donde
  un ambiente es una función `símbolo -> valor` y `apply-env` solo la aplica.
  La procedimental es más corta, pero un ambiente no se puede inspeccionar
  ni imprimir, y para depurar el intérprete interesa ver la cadena. Las dos
  cumplen la misma interfaz, y `value-of` no sabría cuál se usa.
- **Ambiente recursivo.** `ambiente-recursivo` guarda los nombres, los
  parámetros y los cuerpos, **no** las clausuras. `apply-env` arma la
  clausura cada vez que se busca el nombre, con el mismo ambiente recursivo
  como ambiente de creación. Así se evita la circularidad: no hace falta
  crear una clausura que contenga un ambiente que contenga esa misma
  clausura. Al tener las listas de todos los procedimientos del `letrec`,
  cada cuerpo ve a todos los demás, y por eso funciona la recursión mutua.
  Es la técnica de `extend-env-rec` de EOPL (§3.4), generalizada a varios
  procedimientos con varios parámetros.

### 4.2 Almacén y modelo de memoria

- **Representación.** Una lista de valores en una variable global
  (`the-almacen`). La referencia es la posición. EOPL (§4.2) usa la misma
  idea con `newref`, `deref` y `setref!`. Aquí las operaciones se llaman
  `almacen-reservar!`, `almacen-leer` y `almacen-escribir!`.
- **Separación ambiente / almacén.** El ambiente es inmutable y se extiende.
  El almacén es la única estructura que cambia. Que nadie fuera de la
  sección 5 toque `the-almacen` es lo que permitió agregar las transacciones
  sin cambiar ni una línea de `eval-set` ni de `eval-ref`.
- **Referencias explícitas** (`ref`, `deref`, `set`). Ver las secciones 3.5 y
  3.6.

### 4.3 Transacciones

- **Qué se anota.** Al abrir, el tamaño del almacén. En la **primera**
  escritura de cada celda que ya existía, el par (posición, valor anterior).
  Las escrituras siguientes a la misma celda no se anotan. La sección 3.4
  demuestra por qué basta con la primera.
- **Celdas creadas adentro.** No se anotan. Al revertir, el almacén se corta
  al tamaño de entrada y desaparecen. Funciona porque las celdas nuevas
  siempre van al final.
- **Anidamiento.** Hay una pila de transacciones. Las escrituras anotan solo
  en el tope. Al confirmar, la hija pasa a la padre lo que esta necesita.
  Al revertir, la hija deshace solo lo suyo.
- **Salida no local.** `abort` debe abandonar la evaluación en curso, por
  profunda que sea, y volver al `atomic` más interno. Se implementa con
  continuaciones, como las excepciones de EOPL (§5.4):
  `call-with-current-continuation` captura el punto de retorno del bloque, y
  `abort` lo invoca con `(aborto mensaje)`. Una alternativa habría sido que
  cada caso de `value-of` propagara una señal de aborto hacia arriba, pero
  eso habría obligado a modificar todos los casos del intérprete.
- **El manejador corre fuera de la transacción.** Por eso un `abort` en el
  manejador de una hija lo atrapa la padre.
- **Efectos reversibles e irreversibles.** Las escrituras en el almacén son
  reversibles porque el almacén es una estructura del intérprete que guarda
  su historia. La consola no lo es: lo que `print` ya envió a la salida
  estándar no se puede borrar. Para que la consola fuera reversible habría
  que acumular la salida en un búfer y descartarlo al abortar, pero el
  enunciado pide lo contrario (ejemplo 8). El efecto de `print` es
  observable aunque el bloque aborte.

### 4.4 Primitivas

- **Aridad fija** (respuesta a la retroalimentación de la primera entrega).
  Se eligió la aridad de las reglas de tipo: dos operandos para `+ - * / %`,
  las relacionales, `and`, `or` y `concat`, y uno para `not`, `length`,
  `to-string`, `to-number` y `print`. `aridad-primitiva` es la única fuente
  de ese dato: la usan `aplicar-primitiva` y `tipo-de-primitiva`. Un
  programa como `+(1, 2, 3)` lo rechaza el chequeador antes de ejecutarse.
- **Numéricas.** Enteros (exactos de Racket, sin desborde) y flotantes
  (inexactos). Los dos operandos deben ser de la misma clase, porque no hay
  conversión implícita: `+(1, 2.5)` es un error de tipos. Entre enteros, `/`
  es la división entera con `quotient`, que trunca hacia cero
  ($-7/2 = -3$), y `%` es `remainder`, con el signo del dividendo. Entre
  flotantes, `/` es la división real y `%` no se permite.
- **División por cero.** Termina con `eopl:error`: "Division por cero".
  También ocurre con `0.0`. No se devuelve `+inf.0`.
- **Relacionales: casos límite.**
  - `> < >= <=` solo comparan números de la misma clase. No comparan
    cadenas.
  - `==` y `!=` comparan `int`, `float`, `string`, `char` o `bool`, siempre
    del mismo tipo. `==(1, 1.0)` es un error de tipos y no `true`.
    Referencias, procedimientos y registros no se comparan.
  - Entre flotantes, `==` es igualdad exacta: `==(+(0.1, 0.2), 0.3)` es
    `false`, como en cualquier representación binaria.
  - `and` y `or` **no** hacen cortocircuito. Son primitivas, y `eval-prim`
    evalúa los dos operandos antes de aplicarlas, así que
    `and(false, abort("x"))` aborta. Para condiciones con efecto se usa
    `if`.
- **Cadenas: representación interna.** Una cadena del lenguaje es una cadena
  inmutable de Racket dentro de `valor-cadena`, y un carácter es un `char`
  de Racket dentro de `valor-caracter`. El scanner entrega el token con las
  comillas, y `value-of` las quita con `substring`. No hay secuencias de
  escape. `length` cuenta caracteres (`string-length`), `concat` usa
  `string-append` y crea una cadena nueva, y `to-string` es `valor->texto`:
  `to-string(true)` es `"true"` y `to-string(3.5)` es `"3.5"`.
- **Conversión.** `to-number : string -> int`. El tipo del resultado tiene
  que conocerse antes de ejecutar, así que solo acepta textos que
  representen enteros. `to-number("2.5")` termina con un error.
- **`print`** escribe `valor->texto` del argumento y un salto de línea, y
  devuelve `unit`.

### 4.5 Flujo de control

- **`begin`** evalúa sus expresiones de izquierda a derecha y devuelve la
  última. La gramática garantiza al menos una.
- **`if` / `elif` / `else`.** El `if` y sus `elif` se convierten en dos listas
  paralelas (pruebas y ramas), y `eval-if` las recorre en orden: evalúa una
  prueba, y si es `true` evalúa su rama y nada más; si es `false` pasa a la
  siguiente; si se acaban, evalúa el `else`. Una prueba no booleana termina
  con `eopl:error` y no se delega en el `if` de Racket, que trataría
  cualquier valor distinto de `#f` como verdadero.
- **`while`** es recursión de cola en Racket: no consume pila por vuelta.
  Devuelve `unit`.
- **`atomic` / `abort`** son el único flujo no local. `abort` abandona todo
  el cálculo pendiente hasta el `atomic` más interno (sección 4.3).

```mermaid
flowchart TD
  A[atomic cuerpo onfail m manejador] --> B[abrir transacción y guardar salida]
  B --> C[evaluar cuerpo]
  C -->|termina con v| D[sacar salida y confirmar]
  D --> E[el bloque vale v]
  C -->|abort mensaje| F[saltar a la salida del bloque]
  F --> G[sacar salida y revertir]
  G --> H["evaluar manejador con m = mensaje, fuera de la transacción"]
  H --> I[el bloque vale lo del manejador]
```

### 4.6 Reglas de tipo

Notación: $\Gamma \vdash e : t$ se lee "en el ambiente de tipos $\Gamma$, la
expresión $e$ tiene tipo $t$". $\bot$ es el tipo interno `sin-retorno`, y
$t_1 \sqcup t_2$ es `unir-tipos`: vale $t_2$ si $t_1 = \bot$, vale $t_1$ si
$t_2 = \bot$ o si $t_1 = t_2$, y es un error en otro caso. El chequeador
reporta el primer error, recorriendo el texto de izquierda a derecha, con un
mensaje "se esperaba X y se encontró Y".

**Literales y variables**

$$
\Gamma \vdash n : \texttt{int} \qquad
\Gamma \vdash f : \texttt{float} \qquad
\Gamma \vdash s : \texttt{string} \qquad
\Gamma \vdash c : \texttt{char} \qquad
\Gamma \vdash \texttt{true}, \texttt{false} : \texttt{bool} \qquad
\Gamma \vdash \texttt{unit} : \texttt{unit} \qquad
\frac{\Gamma(x) = t}{\Gamma \vdash x : t}
$$

**`let`**

$$
\frac{\Gamma \vdash e_1 : t_1 \quad \cdots \quad \Gamma \vdash e_n : t_n \qquad
      [x_1 : t_1, \ldots, x_n : t_n]\Gamma \vdash e : t}
     {\Gamma \vdash \texttt{let } x_1 = e_1, \ldots, x_n = e_n \texttt{ in } e \texttt{ end} : t}
$$

**Almacén**

$$
\frac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{ref}(e) : \texttt{ref}(t)}
\qquad
\frac{\Gamma \vdash e : \texttt{ref}(t)}{\Gamma \vdash \texttt{deref}(e) : t}
\qquad
\frac{\Gamma \vdash e_1 : \texttt{ref}(t) \quad \Gamma \vdash e_2 : t}
     {\Gamma \vdash \texttt{set } e_1 := e_2 : \texttt{unit}}
$$

**Secuencia, condicional y ciclo**

$$
\frac{\Gamma \vdash e_1 : t_1 \quad \cdots \quad \Gamma \vdash e_n : t_n}
     {\Gamma \vdash \texttt{begin } e_1; \ldots; e_n \texttt{ end} : t_n}
\qquad
\frac{\Gamma \vdash p : \texttt{bool} \quad \Gamma \vdash c : t}
     {\Gamma \vdash \texttt{while } p \texttt{ do } c \texttt{ end} : \texttt{unit}}
$$

$$
\frac{\Gamma \vdash p_i : \texttt{bool} \;\; (0 \le i \le k) \qquad
      \Gamma \vdash r_i : t_i \;\; (0 \le i \le k) \qquad \Gamma \vdash r_e : t_e}
     {\Gamma \vdash \texttt{if } p_0 \texttt{ then } r_0
        \;\texttt{elif}\; p_1 \texttt{ then } r_1 \cdots
        \texttt{ else } r_e \texttt{ end} : t_0 \sqcup \cdots \sqcup t_k \sqcup t_e}
$$

**Primitivas** (aridad fija; $\nu \in \lbrace\texttt{int}, \texttt{float}\rbrace$ y
$\kappa \in \lbrace\texttt{int}, \texttt{float}, \texttt{string}, \texttt{char}, \texttt{bool}\rbrace$)

| Primitiva | Tipo |
|---|---|
| `+ - * /` | $\nu \times \nu \to \nu$ |
| `%` | $\texttt{int} \times \texttt{int} \to \texttt{int}$ |
| `> < >= <=` | $\nu \times \nu \to \texttt{bool}$ |
| `== !=` | $\kappa \times \kappa \to \texttt{bool}$ |
| `and or` | $\texttt{bool} \times \texttt{bool} \to \texttt{bool}$ |
| `not` | $\texttt{bool} \to \texttt{bool}$ |
| `concat` | $\texttt{string} \times \texttt{string} \to \texttt{string}$ |
| `length` | $\texttt{string} \to \texttt{int}$ |
| `to-string` | $t \to \texttt{string}$ para todo $t$ |
| `to-number` | $\texttt{string} \to \texttt{int}$ |
| `print` | $t \to \texttt{unit}$ para todo $t$ |

**Procedimientos**

$$
\frac{[x_1 : t_1, \ldots, x_n : t_n]\Gamma \vdash e : t}
     {\Gamma \vdash \texttt{proc } (x_1 : t_1, \ldots, x_n : t_n)\ e \texttt{ end} : (t_1, \ldots, t_n \to t)}
$$

$$
\frac{\Gamma \vdash e_0 : (t_1, \ldots, t_n \to t) \quad
      \Gamma \vdash e_1 : t_1 \quad \cdots \quad \Gamma \vdash e_n : t_n}
     {\Gamma \vdash \texttt{apply } e_0(e_1, \ldots, e_n) : t}
$$

**`letrec`** (el tipo declarado entra al ambiente **antes** de chequear los
cuerpos; $\Gamma' = [f_1 : (\vec{t}_1 \to s_1), \ldots, f_k : (\vec{t}_k \to s_k)]\Gamma$)

$$
\frac{[\vec{x}_i : \vec{t}_i]\Gamma' \vdash e_i : s_i \;\; (1 \le i \le k) \qquad
      \Gamma' \vdash e : t}
     {\Gamma \vdash \texttt{letrec } s_1\, f_1(\vec{x}_1 : \vec{t}_1) = e_1 \cdots
        s_k\, f_k(\vec{x}_k : \vec{t}_k) = e_k \texttt{ in } e \texttt{ end} : t}
$$

**Transacciones**

$$
\frac{\Gamma \vdash c : t_c \quad [m : \texttt{string}]\Gamma \vdash h : t_h}
     {\Gamma \vdash \texttt{atomic } c \texttt{ onfail } (m)\ h \texttt{ end} : t_c \sqcup t_h}
\qquad
\frac{\Gamma \vdash e : \texttt{string}}{\Gamma \vdash \texttt{abort}(e) : \bot}
$$

**Registros** (con `record R { c_1 : t_1, ..., c_n : t_n }` declarado)

$$
\frac{\lbrace d_1, \ldots, d_n \rbrace = \lbrace c_1, \ldots, c_n \rbrace \text{ sin repetidos} \qquad
      \Gamma \vdash e_j : t_{d_j} \;\; (1 \le j \le n)}
     {\Gamma \vdash \texttt{new } R\ \lbrace d_1 = e_1, \ldots, d_n = e_n \rbrace : R}
\qquad
\frac{\Gamma \vdash e : R \quad c_i \text{ es campo de } R}
     {\Gamma \vdash \texttt{field}(e, c_i) : t_i}
$$

Además, todo tipo escrito en el programa debe estar bien formado: un nombre
usado como tipo debe ser un registro declarado. Los identificadores ligados
juntos no se repiten, en `let`, en los parámetros, en `letrec` y en los
campos.

**El tipo $\bot$.** `abort(E)` no devuelve, así que puede estar donde se
espere cualquier tipo: en `if c then abort("no") else 5 end` el condicional
es `int`. Internamente $\bot$ es un `named-type` con el nombre
`<sin-retorno>`, que ningún programa puede escribir porque no es un
identificador válido. Así se reutiliza el datatype `tipo` de la gramática sin
agregarle variantes. Como $\bot$ solo aparece en posiciones de resultado
(nunca es el tipo declarado de un parámetro), tratarlo como igual a
cualquier tipo no permite que un valor mal tipado llegue a usarse.

---

## 5. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 2.2 (representación de ambientes),
  3.4 (`letrec`), 4.2 (EXPLICIT-REFS), 4.3 (IMPLICIT-REFS), 4.5.1
  (CALL-BY-REFERENCE), 5.4 (excepciones con continuaciones) y 7.3
  (CHECKED).
- Documentación de Racket: `call-with-current-continuation`, `quotient`,
  `remainder`.
- Enunciado del proyecto final TxLang-UV, Septiembre de 2026.

---

## Anexo A. Pruebas, salidas esperadas y casos límite

Se ejecutan con:

```bash
racket pruebas-txlang.rkt     # 112 pruebas: pasadas 112, fallidas 0
racket ejemplos-anexo.rkt     # 10 ejemplos: pasados 10, fallidos 0
```

Cada prueba de `pruebas-txlang.rkt` lleva su salida esperada. `prueba`
compara el valor, `prueba-tipo` compara el tipo, y `prueba-error` exige un
error que contenga el texto esperado.

| Grupo | Pruebas |
|---|---|
| Primera entrega: ambiente, `let`, clausuras, `letrec`, almacén, control, primitivas, parser y `unparse` | 55 |
| Almacén con transacciones (sin parser) | 6 |
| Programas con `atomic` y `abort`, incluido el anidamiento | 9 |
| Registros | 9 |
| Tipos de programas bien tipados | 11 |
| Programas mal tipados | 22 |

**Programas mal tipados y el error que reporta el chequeador** (ninguno se
evalúa):

| Programa | Error |
|---|---|
| `let bandera = ref(true) in set bandera := 1 end` | `set: se esperaba bool y se encontró int` |
| `deref(5)` | `deref: se esperaba ref(T) y se encontró int` |
| `+(1, true)` | `+: se esperaba int o float y se encontró bool` |
| `+(1, 2.5)` | `+: se esperaba int y se encontró float` |
| `%(5.0, 2.0)` | `%: se esperaba int y se encontró float` |
| `if 1 then 2 else 3 end` | `if: se esperaba bool y se encontró int` |
| `if true then 1 else "uno" end` | `if: se esperaba int y se encontró string` |
| `while 1 do unit end` | `while: se esperaba bool y se encontró int` |
| `apply proc (x: int) x end (true)` | `apply: argumento 1: se esperaba int y se encontró bool` |
| `apply 5 (1)` | `apply: se esperaba un procedimiento y se encontró int` |
| `let f = proc (x: int) x end in apply f (1, 2) end` | `apply: se esperaban 1 argumentos y llegaron 2` |
| `letrec int f (n: int) = true in apply f(1) end` | `letrec: f declara int y su cuerpo es bool` |
| `atomic 1 onfail (m) m end` | `atomic: se esperaba int y se encontró string` |
| `atomic abort("x") onfail (m) +(m, 1) end` | `+: se esperaba int o float y se encontró string` |
| `atomic abort(42) onfail (m) 0 end` | `abort: se esperaba string y se encontró int` |
| `record Punto { x: int, y: int } new Punto { x = 1, y = true }` | `new: campo y de Punto: se esperaba int y se encontró bool` |
| `field(5, x)` | `field: se esperaba un registro y se encontró int` |
| `concat("a", 1)` | `concat: se esperaba string y se encontró int` |
| `==(ref(1), ref(1))` | `==: se esperaba int, float, string, char o bool y se encontró ref(int)` |
| `proc (x: Fantasma) x end` | `tipos: el tipo Fantasma no esta declarado` |
| `+(1, 2, 3)` | `+: requiere 2 operando(s) y llegaron 3` |
| `let x = 1, x = 2 in x end` | `let: el identificador x aparece dos veces` |

El segundo caso del ejemplo 9 del anexo, `deref(5)`, está en la tabla.
`if true then 1 else "uno" end` muestra que un programa mal tipado no se
evalúa: sin chequeador, el intérprete devolvería 1.

**Casos límite cubiertos por las pruebas:**

- División entera con negativos (`/(-7, 2)` es `-3`) y división por cero.
- Aridad: `+` con tres operandos y `not` con dos.
- `to-number` con un texto no numérico y con un decimal.
- Escribir dos veces la misma celda dentro de un bloque que aborta: vuelve
  al valor de entrada, no al intermedio.
- Una celda creada dentro de un bloque que aborta: la siguiente referencia
  reutiliza su posición (`<ref 1>`).
- Una hija que confirma y una padre que aborta: se deshace también lo de la
  hija.
- Un `abort` dentro del manejador de la hija, atrapado por la padre.
- Un `abort` lanzado desde dentro de un procedimiento, que revierte todo el
  bloque.
- Un `abort` fuera de todo `atomic`.
- Registros con un campo faltante, uno sobrante, uno repetido, un `field`
  de un campo inexistente y un `new` de un registro no declarado.
