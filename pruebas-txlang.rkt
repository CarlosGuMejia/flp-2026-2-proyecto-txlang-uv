#lang eopl
;Autores: Juan Eduardo Calderon Jaramillo 2611001, Carlos Humberto Gutierrez 2059817, Jesus David Lopez Diaz  202611029

#|
  Batería de pruebas del interpretador de TxLang-UV.

  Cada prueba compara el texto que devuelve `correr` con el que se espera, o
  comprueba que un programa se rechace. La primera entrega deja aquí al
  menos 15 programas que cubran todo su alcance; la segunda, al menos 20 que
  cubran el proyecto completo y al menos 5 programas mal tipados con el
  error que el chequeador reporta en cada uno.

  Se ejecuta con:  racket pruebas-txlang.rkt
|#

(require (only-in racket/base with-handlers exn:fail? exn-message))
(require "interprete-txlang.rkt")

(define pasadas 0)
(define fallidas 0)

;; Corre el programa y, si aborta, devuelve el mensaje precedido de ERROR.
(define intentar
  (lambda (texto)
    (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
      (correr texto))))

(define empieza-con-error?
  (lambda (texto)
    (and (>= (string-length texto) 5) (string=? (substring texto 0 5) "ERROR"))))

(define verificar
  (lambda (etiqueta obtenido esperado)
    (if (string=? obtenido esperado)
        (begin (set! pasadas (+ pasadas 1))
               (eopl:printf "  ok    ~a~%" etiqueta))
        (begin (set! fallidas (+ fallidas 1))
               (eopl:printf "  FALLA ~a: se esperaba ~s y llegó ~s~%"
                            etiqueta esperado obtenido)))))

;; El programa devuelve el texto esperado.
(define prueba
  (lambda (etiqueta texto esperado)
    (verificar etiqueta (intentar texto) esperado)))

;; El chequeador asigna al programa el tipo esperado.
(define prueba-tipo
  (lambda (etiqueta texto esperado)
    (verificar etiqueta
               (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
                 (tipo-del-programa texto))
               esperado)))

;; El programa se rechaza, por el chequeador o por el intérprete.
(define prueba-rechazo
  (lambda (etiqueta texto)
    (let ((r (intentar texto)))
      (if (empieza-con-error? r)
          (begin (set! pasadas (+ pasadas 1))
                 (eopl:printf "  ok    ~a  [~a]~%" etiqueta r))
          (begin (set! fallidas (+ fallidas 1))
                 (eopl:printf "  FALLA ~a: se esperaba un rechazo y llegó ~s~%" etiqueta r))))))

;; unparse del árbol de un texto vuelve a parsear al mismo árbol.
(define ida-y-vuelta
  (lambda (etiqueta texto)
    (let ((una (unparse (scan&parse texto))))
      (verificar etiqueta (unparse (scan&parse una)) una))))

;;; ==========================================================
;;; Primera entrega: léxico, gramática, unparse y núcleo
;;; ==========================================================

(eopl:printf "~%== Primera entrega ==~%")

(prueba "literal entero" "42" "42")
(ida-y-vuelta "unparse de un literal" "42")

;; Agregue aquí las pruebas de la primera entrega: literales de cada clase,
;; let, ref/deref/set, begin, if con elif, while, cada primitiva, proc y
;; apply, letrec con recursión mutua. Por ejemplo:
;;
;; (prueba "let y suma" "let a = 1, b = 2 in +(a, b) end" "3")
;; (prueba "una celda" "let c = ref(0) in begin set c := 5; deref(c) end end" "5")
;; (prueba-rechazo "if con prueba no booleana" "if 1 then 2 else 3 end")

;; ---- Ambientes, valores, let, clausuras y letrec ----------------------

;; Prueba directa: no pasa por el parser. Si el procedimiento aborta, el
;; resultado es el mensaje precedido de ERROR.
(define prueba-directa
  (lambda (etiqueta thunk esperado)
    (verificar etiqueta
               (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
                 (thunk))
               esperado)))

(define termina-con?
  (lambda (texto sufijo)
    (let ((n (string-length texto)) (m (string-length sufijo)))
      (and (>= n m) (string=? (substring texto (- n m) n) sufijo)))))

;; El procedimiento debe abortar con un mensaje que termina en el sufijo.
(define prueba-directa-error
  (lambda (etiqueta thunk sufijo)
    (let ((r (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
               (thunk))))
      (if (and (empieza-con-error? r) (termina-con? r sufijo))
          (begin (set! pasadas (+ pasadas 1))
                 (eopl:printf "  ok    ~a  [~a]~%" etiqueta r))
          (begin (set! fallidas (+ fallidas 1))
                 (eopl:printf "  FALLA ~a: se esperaba un error que termine en ~s y llegó ~s~%"
                              etiqueta sufijo r))))))

;; Sin gramática: sirven desde ya, con los ASTs armados a mano.
(define amb-prueba
  (ambiente-extendido '(x y) (list (valor-entero 1) (valor-booleano #t))
    (ambiente-extendido '(x z) (list (valor-cadena "viejo") (valor-flotante 2.5))
      (ambiente-vacio))))

(define amb-rec
  (ambiente-recursivo '(f) (list '(a)) (list (lit-exp 7)) (ambiente-vacio)))

(prueba-directa "apply-env: la ligadura nueva tapa a la vieja"
  (lambda () (valor->texto (apply-env amb-prueba 'x))) "1")
(prueba-directa "apply-env: busca en el ambiente exterior"
  (lambda () (valor->texto (apply-env amb-prueba 'z))) "2.5")
(prueba-directa-error "apply-env: variable inexistente"
  (lambda () (apply-env amb-prueba 'w)) "No se encuentra la variable w")
(prueba-directa "ambiente recursivo: la clausura se ve a sí misma"
  (lambda ()
    (cases valor (apply-env amb-rec 'f)
      (valor-clausura (params cuerpo amb) (valor->texto (apply-env amb 'f)))
      (else "no es clausura")))
  "<procedimiento>")
(prueba-directa "aplicar-clausura de un procedimiento recursivo"
  (lambda () (valor->texto (aplicar-clausura (apply-env amb-rec 'f) (list (valor-entero 0)))))
  "7")
(prueba-directa "valor->texto de cada valor"
  (lambda ()
    (apply string-append
           (map (lambda (v) (string-append (valor->texto v) "|"))
                (list (valor-entero 42) (valor-flotante 2.5) (valor-cadena "hola")
                      (valor-caracter #\a) (valor-booleano #f) (valor-unit)))))
  "42|2.5|hola|a|false|unit|")
(prueba-directa-error "aplicar-clausura con argumentos de menos"
  (lambda ()
    (aplicar-clausura (eval-proc '(a b) (lit-exp 1) (ambiente-vacio)) (list (valor-entero 1))))
  "llegaron 1")
(prueba-directa-error "eval-apply con un operador que no es procedimiento"
  (lambda () (eval-apply (lit-exp 5) '() (ambiente-vacio)))
  "no es un procedimiento")

;; Con gramática: pasan cuando value-of llame a eval-let, eval-proc,
;; eval-apply y eval-letrec (y la gramática tenga var-exp, let, proc, apply
;; y letrec). Si la sintaxis de letrec con varios procedimientos es otra,
;; se ajusta el texto de la prueba 4.
(prueba "1. let y ambiente"
  "let a = 1, b = 2 in +(a, b) end" "3")
(prueba "2. las ligaduras de un let no se ven entre sí"
  "let x = 1 in let x = 10, y = x in +(x, y) end end" "11")
(prueba "3. la clausura usa el ambiente donde se creó"
  "let x = 5 in let f = proc (y: int) +(x, y) end in let x = 100 in apply f (1) end end end" "6")
(prueba "4. letrec con recursión mutua"
  "letrec bool par (n: int) = if ==(n, 0) then true else apply impar (-(n, 1)) end
          bool impar (n: int) = if ==(n, 0) then false else apply par (-(n, 1)) end
   in apply par (10) end" "true")
(prueba "5. letrec con recursión simple"
  "letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end
   in apply fact (5) end" "120")
(prueba-rechazo "variable que no existe" "let a = 1 in b end")
(prueba-rechazo "apply de algo que no es procedimiento" "apply 5 (1)")
(prueba-rechazo "apply con argumentos de más"
  "let f = proc (x: int) x end in apply f (1, 2) end")

  ;; ---- Almacén: reservar, leer, escribir, ref/deref/set (Carlos) ---------

(prueba-directa "almacen: referencias consecutivas"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (let ((r0 (almacen-reservar! (valor-entero 10))))
        (let ((r1 (almacen-reservar! (valor-entero 20))))
          (string-append (number->string r0) (number->string r1))))))
  "01")

(prueba-directa "almacen: escribir cambia solo la celda indicada"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (let ((r0 (almacen-reservar! (valor-entero 1))))
        (let ((r1 (almacen-reservar! (valor-entero 2))))
          (begin
            (almacen-escribir! r0 (valor-entero 99))
            (string-append (valor->texto (almacen-leer r0)) "|"
                           (valor->texto (almacen-leer r1))))))))
  "99|2")

(prueba-directa "eval-ref reserva y devuelve una referencia"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (valor->texto (eval-ref (lit-exp 5) (ambiente-vacio)))))
  "<ref 0>")

(prueba-directa "set-valor! y deref-valor: lo escrito se lee"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (let ((vref (eval-ref (lit-exp 0) (ambiente-vacio))))
        (begin
          (set-valor! vref (valor-entero 7))
          (valor->texto (deref-valor vref))))))
  "7")

(prueba-directa "set-valor! devuelve unit"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (let ((vref (eval-ref (lit-exp 0) (ambiente-vacio))))
        (valor->texto (set-valor! vref (valor-entero 1))))))
  "unit")

(prueba-directa-error "deref de algo que no es una referencia"
  (lambda () (deref-valor (valor-entero 5)))
  "no es una referencia")

(prueba-directa-error "almacen-leer con referencia inexistente"
  (lambda () (begin (inicializar-almacen!) (almacen-leer 3)))
  "Referencia invalida: 3")

;; ---- Primitivas y control (Carlos) ------------------------------------

(define prim
  (lambda (op args) (valor->texto (aplicar-primitiva op args))))

(define e valor-entero)   ; abreviatura solo para estas pruebas
(define s valor-cadena)

(prueba-directa "primitivas: suma de dos enteros"
  (lambda () (prim '+ (list (e 1) (e 2)))) "3")
(prueba-directa-error "primitivas: aridad fija, + con tres operandos"
  (lambda () (prim '+ (list (e 1) (e 2) (e 3)))) "requiere 2 operando(s) y llegaron 3")
(prueba-directa-error "primitivas: aridad fija, not con dos operandos"
  (lambda () (prim 'not (list (valor-booleano #t) (valor-booleano #f))))
  "requiere 1 operando(s) y llegaron 2")
(prueba-directa "primitivas: resta, división entera y módulo"
  (lambda () (string-append (prim '- (list (e 10) (e 3))) "|"
                            (prim '/ (list (e 7) (e 2))) "|"
                            (prim '/ (list (e -7) (e 2))) "|"
                            (prim '% (list (e 7) (e 3)))))
  "7|3|-3|1")
(prueba-directa "primitivas: división de flotantes"
  (lambda () (prim '/ (list (valor-flotante 7.0) (valor-flotante 2.0)))) "3.5")
(prueba-directa "primitivas: flotantes"
  (lambda () (prim '+ (list (valor-flotante 1.5) (valor-flotante 2.5)))) "4.0")
(prueba-directa-error "primitivas: división por cero"
  (lambda () (prim '/ (list (e 4) (e 0)))) "Division por cero")
(prueba-directa-error "primitivas: mezclar entero y flotante"
  (lambda () (prim '+ (list (e 1) (valor-flotante 2.5)))) "llego 2.5")
(prueba-directa "primitivas: relacionales e igualdad"
  (lambda () (string-append (prim '< (list (e 1) (e 2))) "|"
                            (prim '== (list (s "a") (s "a"))) "|"
                            (prim '!= (list (e 3) (e 3)))))
  "true|true|false")
(prueba-directa "primitivas: booleanas"
  (lambda () (string-append (prim 'and (list (valor-booleano #t) (valor-booleano #f))) "|"
                            (prim 'or (list (valor-booleano #t) (valor-booleano #f))) "|"
                            (prim 'not (list (valor-booleano #f)))))
  "false|true|true")
(prueba-directa "primitivas: cadenas y conversión"
  (lambda () (string-append (prim 'concat (list (s "ho") (s "la"))) "|"
                            (prim 'length (list (s "hola"))) "|"
                            (prim 'to-number (list (s "42"))) "|"
                            (prim 'to-string (list (e 7)))))
  "hola|4|42|7")
(prueba-directa-error "primitivas: to-number de un texto que no es número"
  (lambda () (prim 'to-number (list (s "abc")))) "no es un numero entero valido")
(prueba-directa-error "primitivas: to-number solo acepta enteros"
  (lambda () (prim 'to-number (list (s "2.5")))) "2.5 no es un numero entero valido")
(prueba-directa "primitivas: print devuelve unit"
  (lambda () (prim 'print (list (s "hola desde print")))) "unit")
(prueba-directa "eval-begin devuelve el último valor"
  (lambda () (valor->texto (eval-begin (list (lit-exp 1) (lit-exp 2) (lit-exp 3))
                                       (ambiente-vacio))))
  "3")
(prueba-directa-error "eval-if con prueba que no es booleana"
  (lambda () (eval-if (list (lit-exp 1)) (list (lit-exp 2)) (lit-exp 3) (ambiente-vacio)))
  "se esperaba un booleano y llego 1")

;; Con gramática (pasan cuando David conecte todo):
(prueba "una celda: ref, set y deref"
  "let c = ref(0) in begin set c := 5; deref(c) end end" "5")
(prueba "while cuenta hasta 3"
  "let c = ref(0) in begin while <(deref(c), 3) do set c := +(deref(c), 1) end; deref(c) end end" "3")
(prueba "if con elif"
  "if ==(1, 2) then 10 elif ==(1, 1) then 20 else 30 end" "20")
(prueba "primitiva desde el parser" "+(1, 2)" "3")  

;; ---- Parser y unparse (David) ----------------------------------------
;; BLOQUE PARA PEGAR en pruebas-txlang.rkt, dentro de la primera entrega: justo
;; antes del titulo ";;; Segunda entrega". Usa las ayudas que ya trae el archivo
;; (verificar, ida-y-vuelta, prueba-rechazo) y no requiere rackunit.

;; prueba-unparse : string x string x string -> void
;; El unparse del árbol de un texto da exactamente el texto esperado.
(define prueba-unparse
  (lambda (etiqueta texto esperado)
    (verificar etiqueta
               (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
                 (unparse (scan&parse texto)))
               esperado)))

(prueba-unparse "unparse 1: enteros con signo y flotantes"
  "let x = -1, y = 3.5 in x end" "let x = -1, y = 3.5 in x end")
(prueba-unparse "unparse 1b: entero negativo suelto" "-7" "-7")
(prueba-unparse "unparse 2: los comentarios de línea y de bloque se ignoran"
  "#| bloque |# // linea
 42" "42")
(prueba-unparse "unparse 2b: comentario de bloque entre ligaduras"
  "let x = 1 #| medio |#, y = 2 in x end" "let x = 1, y = 2 in x end")
(prueba-unparse "unparse 3: registro, new y field"
  "record punto { x : int, y : int } let p = new punto { x = 1, y = 2 } in field(p, x) end"
  "record punto { x : int, y : int } let p = new punto { x = 1, y = 2 } in field(p, x) end")
(prueba-unparse "unparse 4: ref, begin, if con elif y while"
  "let r = ref(0) in begin set r := +(deref(r), 1); while <(deref(r), 3) do unit end; if >(1, 2) then 1 elif ==(1, 1) then 2 else 3 end end end"
  "let r = ref(0) in begin set r := +(deref(r), 1); while <(deref(r), 3) do unit end; if >(1, 2) then 1 elif ==(1, 1) then 2 else 3 end end end")
(prueba-unparse "unparse 5: proc con tipo de procedimiento"
  "proc(x : int, f : (int -> int)) apply f(x) end" "proc(x : int, f : (int -> int)) apply f(x) end")
(ida-y-vuelta "ida y vuelta: letrec con tipos"
  "letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end")
(ida-y-vuelta "ida y vuelta: atomic, abort y onfail"
  "atomic begin abort(1); 2 end onfail(e) 0 end")
(prueba-rechazo "parser: un if sin else se rechaza" "if true then 1 end")
;;; ==========================================================
;;; Segunda entrega: transacciones, registros y tipos
;;; ==========================================================

(eopl:printf "~%== Segunda entrega ==~%")

;; Agregue aquí las pruebas de la segunda entrega: bloques atomic que
;; confirman y que revierten, anidamiento, registros, y al menos cinco
;; programas mal tipados con prueba-rechazo o prueba-tipo. Por ejemplo:
;;
;; (prueba-tipo "tipo de un proc" "proc (x: int) x end" "(int -> int)")
;; (prueba-rechazo "suma de int y bool" "+(1, true)")

;; ---- Almacén con transacciones, sin parser (Carlos) -------------------

;; Contenido de todo el almacén como texto: "v0|v1|...".
(define almacen->texto
  (lambda ()
    (letrec ((recorrer (lambda (i)
                         (if (>= i (length the-almacen))
                             ""
                             (string-append (valor->texto (almacen-leer i)) "|"
                                            (recorrer (+ i 1)))))))
      (recorrer 0))))

(prueba-directa "transacción: revertir deja el valor de entrada aunque se escriba dos veces"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (almacen-reservar! (e 1))
      (almacen-reservar! (e 2))
      (almacen-abrir-transaccion!)
      (almacen-escribir! 0 (e 10))
      (almacen-escribir! 0 (e 20))
      (almacen-escribir! 1 (e 30))
      (let ((dentro (almacen->texto)))
        (begin
          (almacen-revertir-transaccion!)
          (string-append dentro " -> " (almacen->texto))))))
  "20|30| -> 1|2|")

(prueba-directa "transacción: revertir descarta las celdas creadas adentro"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (almacen-reservar! (e 1))
      (almacen-abrir-transaccion!)
      (almacen-reservar! (e 7))
      (almacen-escribir! 1 (e 8))
      (almacen-revertir-transaccion!)
      (string-append (almacen->texto) " abiertas="
                     (number->string (almacen-transacciones-abiertas)))))
  "1| abiertas=0")

(prueba-directa "transacción: confirmar deja las escrituras"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (almacen-reservar! (e 1))
      (almacen-abrir-transaccion!)
      (almacen-escribir! 0 (e 5))
      (almacen-reservar! (e 6))
      (almacen-confirmar-transaccion!)
      (almacen->texto)))
  "5|6|")

(prueba-directa "transacción anidada: la hija que revierte deshace solo lo suyo"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (almacen-reservar! (e 1))
      (almacen-reservar! (e 1))
      (almacen-abrir-transaccion!)
      (almacen-escribir! 0 (e 2))
      (almacen-abrir-transaccion!)
      (almacen-escribir! 0 (e 50))
      (almacen-escribir! 1 (e 99))
      (almacen-revertir-transaccion!)
      (let ((tras-hija (almacen->texto)))
        (begin
          (almacen-confirmar-transaccion!)
          (string-append tras-hija " -> " (almacen->texto))))))
  "2|1| -> 2|1|")

(prueba-directa "transacción anidada: lo que la hija confirmó lo revierte la padre"
  (lambda ()
    (begin
      (inicializar-almacen!)
      (almacen-reservar! (e 1))
      (almacen-reservar! (e 1))
      (almacen-abrir-transaccion!)
      (almacen-reservar! (e 3))          ; celda 2, creada por la padre
      (almacen-abrir-transaccion!)
      (almacen-escribir! 1 (e 99))
      (almacen-escribir! 2 (e 4))        ; la hija escribe una celda de la padre
      (almacen-confirmar-transaccion!)
      (let ((tras-hija (almacen->texto)))
        (begin
          (almacen-revertir-transaccion!)
          (string-append tras-hija " -> " (almacen->texto))))))
  "1|99|4| -> 1|1|")

(prueba-directa-error "transacción: revertir sin transacción abierta"
  (lambda () (begin (inicializar-almacen!) (almacen-revertir-transaccion!)))
  "no hay ninguna transaccion abierta")

;; ---- Programas con atomic y abort (Carlos) -----------------------------

(define contiene?
  (lambda (texto fragmento)
    (let ((n (string-length texto)) (m (string-length fragmento)))
      (letrec ((desde (lambda (i)
                        (cond ((> (+ i m) n) #f)
                              ((string=? (substring texto i (+ i m)) fragmento) #t)
                              (else (desde (+ i 1)))))))
        (desde 0)))))

;; El programa se rechaza y el mensaje contiene el fragmento esperado.
(define prueba-error
  (lambda (etiqueta texto fragmento)
    (let ((r (intentar texto)))
      (if (and (empieza-con-error? r) (contiene? r fragmento))
          (begin (set! pasadas (+ pasadas 1))
                 (eopl:printf "  ok    ~a  [~a]~%" etiqueta r))
          (begin (set! fallidas (+ fallidas 1))
                 (eopl:printf "  FALLA ~a: se esperaba un error con ~s y llegó ~s~%"
                              etiqueta fragmento r))))))

(prueba "atomic que confirma: el bloque vale lo del cuerpo y la escritura queda"
  "let c = ref(1) in
     let v = atomic begin set c := 7; +(deref(c), 1) end onfail (m) 0 end
     in +(*(v, 10), deref(c)) end
   end"
  "87")
(prueba "atomic que aborta: el bloque vale lo del manejador y la celda vuelve"
  "let c = ref(1) in
     let v = atomic begin set c := 7; abort(\"no\") end onfail (m) -1 end
     in +(*(v, 10), deref(c)) end
   end"
  "-9")
(prueba "dentro del bloque deref ve lo tentativo; afuera, lo revertido"
  "let c = ref(1) in
     let m = atomic begin set c := 5; abort(to-string(deref(c))) end onfail (m) m end
     in concat(m, concat(\"/\", to-string(deref(c)))) end
   end"
  "5/1")
(prueba "las celdas creadas en un bloque que aborta se descartan"
  "let a = ref(0) in
     begin
       atomic begin ref(1); ref(2); abort(\"x\") end onfail (m) unit end;
       to-string(ref(9))
     end
   end"
  "<ref 1>")
(prueba "abort salta desde dentro de un procedimiento y revierte todo el bloque"
  "let saldo = ref(100),
       retirar = proc (r: ref(int), x: int)
                   if <(deref(r), x) then abort(\"no alcanza\")
                   else set r := -(deref(r), x) end
                 end
   in begin
        atomic begin apply retirar(saldo, 30); apply retirar(saldo, 100) end
        onfail (m) unit end;
        deref(saldo)
      end
   end"
  "100")
(prueba "anidadas: la hija que aborta revierte solo lo suyo"
  "let a = ref(1), b = ref(1) in
     begin
       atomic
         begin
           set a := 2;
           atomic begin set b := 99; abort(\"hija\") end onfail (m) unit end;
           set b := +(deref(b), 10)
         end
       onfail (m) unit end;
       +(*(deref(a), 100), deref(b))
     end
   end"
  "211")
(prueba "anidadas: un abort en el manejador de la hija lo atrapa la padre"
  "let a = ref(0) in
     concat(atomic
              begin
                set a := 1;
                atomic abort(\"hija\") onfail (m) abort(concat(\"re-\", m)) end
              end
            onfail (m) m end,
            to-string(deref(a)))
   end"
  "re-hija0")
(prueba "anidadas: lo que la hija confirmó lo deshace la padre al abortar"
  "let a = ref(1) in
     begin
       atomic
         begin
           atomic set a := 2 onfail (m) unit end;
           abort(\"padre\")
         end
       onfail (m) unit end;
       deref(a)
     end
   end"
  "1")
(prueba-error "abort fuera de todo bloque atomic"
  "abort(\"sin bloque\")" "abort fuera de un bloque atomic: sin bloque")

;; ---- Registros (Carlos) ------------------------------------------------

(prueba "registro: los campos se dan en cualquier orden"
  "record Punto { x: int, y: int }
   let p = new Punto { y = 2, x = 10 } in -(field(p, x), field(p, y)) end"
  "8")
(prueba "registro: el valor se imprime con los campos en el orden declarado"
  "record Punto { x: int, y: int }
   to-string(new Punto { y = 2, x = 1 })"
  "Punto { x = 1, y = 2 }")
(prueba "registro: un procedimiento que recibe el registro escribe en su celda"
  "record Cuenta { titular: string, saldo: ref(int) }
   let c = new Cuenta { titular = \"Ana\", saldo = ref(100) },
       depositar = proc (k: Cuenta, x: int)
                     set field(k, saldo) := +(deref(field(k, saldo)), x)
                   end
   in begin apply depositar(c, 50); deref(field(c, saldo)) end end"
  "150")
(prueba "registro: dos records, uno con un campo del tipo del otro"
  "record Punto { x: int, y: int }
   record Linea { desde: Punto, hasta: Punto }
   let l = new Linea { desde = new Punto { x = 0, y = 0 },
                       hasta = new Punto { x = 3, y = 4 } }
   in +(field(field(l, hasta), x), field(field(l, hasta), y)) end"
  "7")
(prueba-error "registro: falta un campo"
  "record Punto { x: int, y: int } new Punto { x = 1 }"
  "al registro Punto le falta el campo y")
(prueba-error "registro: sobra un campo"
  "record Punto { x: int, y: int } new Punto { x = 1, y = 2, z = 3 }"
  "el registro Punto no declara el campo z")
(prueba-error "registro: un campo repetido"
  "record Punto { x: int, y: int } new Punto { x = 1, x = 2, y = 3 }"
  "el campo x aparece dos veces en Punto")
(prueba-error "registro: field de un campo que no existe"
  "record Punto { x: int, y: int } field(new Punto { x = 1, y = 2 }, z)"
  "el registro Punto no tiene el campo z")
(prueba-error "registro: new de un registro no declarado"
  "new Fantasma { x = 1 }"
  "el registro Fantasma no esta declarado")

;; ---- Chequeo de tipos: programas bien tipados (Carlos) -----------------

(prueba-tipo "tipo de un literal" "42" "int")
(prueba-tipo "tipo de un proc" "proc (x: int) x end" "(int -> int)")
(prueba-tipo "tipo de una referencia" "ref(true)" "ref(bool)")
(prueba-tipo "proc que recibe una referencia y un procedimiento"
  "proc (r: ref(int), f: (int -> bool)) apply f(deref(r)) end"
  "(ref(int), (int -> bool) -> bool)")
(prueba-tipo "aritmética de flotantes" "let x = 1.5 in /(x, 2.0) end" "float")
(prueba-tipo "letrec: el tipo declarado permite la recursión mutua"
  "letrec bool par (n: int) = if ==(n, 0) then true else apply impar(-(n, 1)) end
          bool impar (n: int) = if ==(n, 0) then false else apply par(-(n, 1)) end
   in par end"
  "(int -> bool)")
(prueba-tipo "abort es compatible con cualquier tipo esperado"
  "if true then abort(\"no\") else \"si\" end" "string")
(prueba-tipo "atomic: el cuerpo aborta y el manejador fija el tipo"
  "atomic abort(\"x\") onfail (m) length(m) end" "int")
(prueba-tipo "while y print tienen tipo unit"
  "begin while false do print(1) end; print(\"fin\") end" "unit")
(prueba-tipo "el nombre de un registro es un tipo"
  "record Punto { x: int, y: int } new Punto { x = 1, y = 2 }" "Punto")
(prueba-tipo "field devuelve el tipo declarado del campo"
  "record Cuenta { titular: string, saldo: ref(int) }
   field(new Cuenta { titular = \"Ana\", saldo = ref(0) }, saldo)"
  "ref(int)")

;; ---- Chequeo de tipos: programas mal tipados (Carlos) ------------------
;; Cada uno con el error que debe reportar el chequeador: qué esperaba y
;; qué encontró. Ninguno llega a evaluarse.

(prueba-error "mal tipado: escribir un int en una ref(bool) (ejemplo 9)"
  "let bandera = ref(true) in set bandera := 1 end"
  "set: se esperaba bool y se encontró int")
(prueba-error "mal tipado: deref de algo que no es referencia"
  "deref(5)" "deref: se esperaba ref(T) y se encontró int")
(prueba-error "mal tipado: suma de int y bool"
  "+(1, true)" "+: se esperaba int o float y se encontró bool")
(prueba-error "mal tipado: suma de int y float"
  "+(1, 2.5)" "+: se esperaba int y se encontró float")
(prueba-error "mal tipado: % entre flotantes"
  "%(5.0, 2.0)" "%: se esperaba int y se encontró float")
(prueba-error "mal tipado: la prueba de un if no es bool"
  "if 1 then 2 else 3 end" "if: se esperaba bool y se encontró int")
(prueba-error "mal tipado: ramas de distinto tipo (en ejecución daría 1)"
  "if true then 1 else \"uno\" end" "if: se esperaba int y se encontró string")
(prueba-error "mal tipado: la condición de un while no es bool"
  "while 1 do unit end" "while: se esperaba bool y se encontró int")
(prueba-error "mal tipado: argumento de tipo equivocado"
  "apply proc (x: int) x end (true)"
  "apply: argumento 1: se esperaba int y se encontró bool")
(prueba-error "mal tipado: aplicar algo que no es procedimiento"
  "apply 5 (1)" "apply: se esperaba un procedimiento y se encontró int")
(prueba-error "mal tipado: cantidad de argumentos"
  "let f = proc (x: int) x end in apply f (1, 2) end"
  "apply: se esperaban 1 argumentos y llegaron 2")
(prueba-error "mal tipado: el cuerpo de letrec no da el tipo declarado"
  "letrec int f (n: int) = true in apply f(1) end"
  "letrec: f declara int y su cuerpo es bool")
(prueba-error "mal tipado: cuerpo y manejador de atomic de distinto tipo"
  "atomic 1 onfail (m) m end" "atomic: se esperaba int y se encontró string")
(prueba-error "mal tipado: el identificador del manejador es string"
  "atomic abort(\"x\") onfail (m) +(m, 1) end"
  "+: se esperaba int o float y se encontró string")
(prueba-error "mal tipado: abort con algo que no es cadena"
  "atomic abort(42) onfail (m) 0 end" "abort: se esperaba string y se encontró int")
(prueba-error "mal tipado: campo de registro con tipo equivocado"
  "record Punto { x: int, y: int } new Punto { x = 1, y = true }"
  "new: campo y de Punto: se esperaba int y se encontró bool")
(prueba-error "mal tipado: field sobre algo que no es registro"
  "field(5, x)" "field: se esperaba un registro y se encontró int")
(prueba-error "mal tipado: concat con un número"
  "concat(\"a\", 1)" "concat: se esperaba string y se encontró int")
(prueba-error "mal tipado: == entre referencias"
  "==(ref(1), ref(1))"
  "==: se esperaba int, float, string, char o bool y se encontró ref(int)")
(prueba-error "mal tipado: tipo de parámetro no declarado"
  "proc (x: Fantasma) x end" "el tipo Fantasma no esta declarado")
(prueba-error "mal tipado: primitiva con más operandos de los que recibe"
  "+(1, 2, 3)" "+: requiere 2 operando(s) y llegaron 3")
(prueba-error "mal tipado: el mismo identificador dos veces en un let"
  "let x = 1, x = 2 in x end" "let: el identificador x aparece dos veces")

;;; ==========================================================
;;; Resumen
;;; ==========================================================

(eopl:printf "~%==========================================~%")
(eopl:printf "  pasadas ~s, fallidas ~s~%" pasadas fallidas)
(eopl:printf "==========================================~%")