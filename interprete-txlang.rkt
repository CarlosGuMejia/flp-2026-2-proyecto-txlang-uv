#lang eopl
;Autores:  Juan Eduardo Calderon Jaramillo 2611001, Carlos Humberto Gutierrez 2059817, Jesus David Lopez Diaz  202611029

#|
  Interpretador de TxLang-UV.
  Proyecto final del curso Fundamentos de Interpretación y Compilación de
  Lenguajes de Programación, Universidad del Valle.

  El archivo va en nueve secciones, en el orden en que se construye un
  interpretador, la misma división que trae el repositorio base:

    1. Especificación léxica          6. Valores expresados
    2. Especificación gramatical      7. Registros declarados y chequeador de tipos
    3. Unparse                        8. Interpretador: value-of, primitivas,
    4. TAD ambiente                      atomic, abort, new y field
    5. TAD almacén y transacciones    9. Interfaz: interpretar, correr

  interpretar hace, en orden: scan&parse, chequeo de tipos (un programa mal
  tipado no se evalúa) y evaluación con un almacén vacío.
|#
;;; ==========================================================
;;; 1. Especificación léxica
;;; ==========================================================
;; Los dos tipos de comentario, los literales de cada clase y los
;; identificadores. El comentario de bloque no admite | adentro.
;;
;; - // llega hasta el fin del renglón; #| ... |# no admite | adentro.
;; - numero: entero con "-" opcional al inicio. flotante: con punto, también
;;   con "-" opcional.
;; - cadena va entre comillas dobles y caracter entre comillas simples.
;;   SLLGEN entrega estos dos tokens CON sus comillas; value-of las quita.
;; - identificador: empieza con letra y sigue con letras, dígitos, "-", "_" o "?".
;;   Las palabras reservadas son los strings de la gramática, y ante igual
;;   longitud SLLGEN prefiere la palabra reservada: "to-string" es reservada.
;;   Ojo: "int->int" se lee como identificador; en los tipos se escribe "int -> int".

(define especificacion-lexica
  '((espacio (whitespace) skip)
    (comentario-linea ("//" (arbno (not #\newline))) skip)
    (comentario-bloque ("#|" (arbno (not #\|)) "|#") skip)
    (identificador (letter (arbno (or letter digit "-" "_" "?"))) symbol)
    (numero (digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (flotante (digit (arbno digit) "." digit (arbno digit)) number)
    (flotante ("-" digit (arbno digit) "." digit (arbno digit)) number)
    (cadena ("\"" (arbno (not #\")) "\"") string)
    (caracter ("'" (not #\') "'") string)))

;;; ==========================================================
;;; 2. Especificación gramatical
;;; ==========================================================
;; Un datatype por no terminal: programa, declaración de registro, tipo,
;; expresión y primitiva. Los nombres de las variantes los escoge el grupo.
;;
;; SLLGEN no tiene { }+: las repeticiones "una o más" se declaran con
;; separated-list o arbno, que también aceptan cero elementos.

(define especificacion-gramatical
  '((programa ((arbno decl-registro) expresion) un-programa)

    ;; --- declaración de registro ---
    (decl-registro ("record" identificador
                    "{" (separated-list identificador ":" tipo ",") "}")
                   record-decl)

    ;; --- tipos ---
    (tipo ("int") int-type)
    (tipo ("float") float-type)
    (tipo ("bool") bool-type)
    (tipo ("string") string-type)
    (tipo ("char") char-type)
    (tipo ("unit") unit-type)
    (tipo ("ref" "(" tipo ")") ref-type)
    (tipo ("(" (separated-list tipo ",") "->" tipo ")") proc-type)
    (tipo (identificador) named-type)

    ;; --- expresiones ---
    (expresion (numero) lit-exp)
    (expresion (flotante) float-exp)
    (expresion (cadena) string-exp)
    (expresion (caracter) char-exp)
    (expresion ("true") true-exp)
    (expresion ("false") false-exp)
    (expresion ("unit") unit-exp)
    (expresion (identificador) var-exp)
    (expresion ("let" (separated-list identificador "=" expresion ",")
                "in" expresion "end")
               let-exp)
    (expresion ("ref" "(" expresion ")") ref-exp)
    (expresion ("deref" "(" expresion ")") deref-exp)
    (expresion ("set" expresion ":=" expresion) set-exp)
    (expresion ("begin" expresion (arbno ";" expresion) "end") begin-exp)
    (expresion ("if" expresion "then" expresion
                (arbno "elif" expresion "then" expresion)
                "else" expresion "end")
               if-exp)
    (expresion ("while" expresion "do" expresion "end") while-exp)
    (expresion (primitiva "(" (separated-list expresion ",") ")") prim-exp)
    (expresion ("proc" "(" (separated-list identificador ":" tipo ",") ")"
                expresion "end")
               proc-exp)
    (expresion ("apply" expresion "(" (separated-list expresion ",") ")")
               apply-exp)
    (expresion ("letrec"
                (arbno tipo identificador
                       "(" (separated-list identificador ":" tipo ",") ")"
                       "=" expresion)
                "in" expresion "end")
               letrec-exp)
    (expresion ("atomic" expresion "onfail" "(" identificador ")" expresion "end")
               atomic-exp)
    (expresion ("abort" "(" expresion ")") abort-exp)
    (expresion ("new" identificador
                "{" (separated-list identificador "=" expresion ",") "}")
               new-exp)
    (expresion ("field" "(" expresion "," identificador ")") field-exp)

    ;; --- primitivas ---
    (primitiva ("+") sum-prim)
    (primitiva ("-") minus-prim)
    (primitiva ("*") mult-prim)
    (primitiva ("/") div-prim)
    (primitiva ("%") mod-prim)
    (primitiva (">") mayor-prim)
    (primitiva ("<") menor-prim)
    (primitiva (">=") mayorigual-prim)
    (primitiva ("<=") menorigual-prim)
    (primitiva ("==") igual-prim)
    (primitiva ("!=") diferente-prim)
    (primitiva ("and") and-prim)
    (primitiva ("or") or-prim)
    (primitiva ("not") not-prim)
    (primitiva ("concat") concat-prim)
    (primitiva ("length") length-prim)
    (primitiva ("to-string") tostring-prim)
    (primitiva ("to-number") tonumber-prim)
    (primitiva ("print") print-prim)))

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)

(define scan&parse
  (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))

;; Muestra los define-datatype que SLLGEN generó a partir de la gramática.
(define mostrar-datatypes
  (lambda ()
    (sllgen:list-define-datatypes especificacion-lexica especificacion-gramatical)))

;; primitiva->simbolo : primitiva -> symbol
;; El símbolo que usa aplicar-primitiva (sección 8) para despachar:
;; + - * / % > < >= <= == != and or not concat length to-string to-number print.
(define primitiva->simbolo
  (lambda (prim)
    (cases primitiva prim
      (sum-prim () '+)
      (minus-prim () '-)
      (mult-prim () '*)
      (div-prim () '/)
      (mod-prim () '%)
      (mayor-prim () '>)
      (menor-prim () '<)
      (mayorigual-prim () '>=)
      (menorigual-prim () '<=)
      (igual-prim () '==)
      (diferente-prim () '!=)
      (and-prim () 'and)
      (or-prim () 'or)
      (not-prim () 'not)
      (concat-prim () 'concat)
      (length-prim () 'length)
      (tostring-prim () 'to-string)
      (tonumber-prim () 'to-number)
      (print-prim () 'print))))

;;; ==========================================================
;;; 3. Unparse: del árbol de sintaxis abstracta al texto
;;; ==========================================================
;; Reconstruye el texto del programa y ese texto vuelve a parsear. La
;; gramática no tiene operadores infijos, así que no hacen falta paréntesis.
;; Los comentarios y los espacios originales no se conservan.

;; unir : lista de string x string -> string
;; Concatena los strings poniendo sep entre cada par.
(define unir
  (lambda (strs sep)
    (cond
      [(null? strs) ""]
      [(null? (cdr strs)) (car strs)]
      [else (string-append (car strs) sep (unir (cdr strs) sep))])))

;; unparse-primitiva : primitiva -> string
(define unparse-primitiva
  (lambda (prim)
    (symbol->string (primitiva->simbolo prim))))

;; unparse-tipo : tipo -> string
(define unparse-tipo
  (lambda (t)
    (cases tipo t
      (int-type () "int")
      (float-type () "float")
      (bool-type () "bool")
      (string-type () "string")
      (char-type () "char")
      (unit-type () "unit")
      (ref-type (interno) (string-append "ref(" (unparse-tipo interno) ")"))
      (proc-type (args res)
                 (string-append "("
                                (unir (map unparse-tipo args) ", ")
                                (if (null? args) "" " ")
                                "-> " (unparse-tipo res) ")"))
      (named-type (nombre) (symbol->string nombre)))))

;; unparse-params : lista de symbol x lista de tipo -> string
;; Produce "x : int, y : bool" para parámetros o campos.
(define unparse-params
  (lambda (ids tipos)
    (unir (map (lambda (id t)
                 (string-append (symbol->string id) " : " (unparse-tipo t)))
               ids tipos)
          ", ")))

;; unparse-expresiones : lista de expresion x string -> string
(define unparse-expresiones
  (lambda (exps sep)
    (unir (map unparse-expresion exps) sep)))

;; unparse-expresion : expresion -> string
(define unparse-expresion
  (lambda (exp)
    (cases expresion exp
      (lit-exp (n) (number->string n))
      (float-exp (x) (number->string x))
      (string-exp (s) s)
      (char-exp (c) c)
      (true-exp () "true")
      (false-exp () "false")
      (unit-exp () "unit")
      (var-exp (id) (symbol->string id))
      (let-exp (ids exps cuerpo)
               (string-append
                "let "
                (unir (map (lambda (id e)
                             (string-append (symbol->string id) " = " (unparse-expresion e)))
                           ids exps)
                      ", ")
                " in " (unparse-expresion cuerpo) " end"))
      (ref-exp (e) (string-append "ref(" (unparse-expresion e) ")"))
      (deref-exp (e) (string-append "deref(" (unparse-expresion e) ")"))
      (set-exp (destino valor-exp)
               (string-append "set " (unparse-expresion destino)
                              " := " (unparse-expresion valor-exp)))
      (begin-exp (primera resto)
                 (string-append "begin " (unparse-expresion primera)
                                (unir (map (lambda (e) (string-append "; " (unparse-expresion e)))
                                           resto)
                                      "")
                                " end"))
      (if-exp (prueba rama elif-pruebas elif-ramas sino)
              (string-append
               "if " (unparse-expresion prueba) " then " (unparse-expresion rama)
               (unir (map (lambda (c a)
                            (string-append " elif " (unparse-expresion c)
                                           " then " (unparse-expresion a)))
                          elif-pruebas elif-ramas)
                     "")
               " else " (unparse-expresion sino) " end"))
      (while-exp (prueba cuerpo)
                 (string-append "while " (unparse-expresion prueba)
                                " do " (unparse-expresion cuerpo) " end"))
      (prim-exp (prim exps)
                (string-append (unparse-primitiva prim) "("
                               (unparse-expresiones exps ", ") ")"))
      (proc-exp (ids tipos cuerpo)
                (string-append "proc(" (unparse-params ids tipos) ") "
                               (unparse-expresion cuerpo) " end"))
      (apply-exp (operador operandos)
                 (string-append "apply " (unparse-expresion operador)
                                "(" (unparse-expresiones operandos ", ") ")"))
      (letrec-exp (tipos-res nombres idss tiposs cuerpos cuerpo)
                  (string-append
                   "letrec "
                   (unir (map (lambda (tr nombre ids tipos c)
                                (string-append (unparse-tipo tr) " " (symbol->string nombre)
                                               "(" (unparse-params ids tipos) ") = "
                                               (unparse-expresion c)))
                              tipos-res nombres idss tiposs cuerpos)
                         " ")
                   " in " (unparse-expresion cuerpo) " end"))
      (atomic-exp (cuerpo var manejador)
                  (string-append "atomic " (unparse-expresion cuerpo)
                                 " onfail(" (symbol->string var) ") "
                                 (unparse-expresion manejador) " end"))
      (abort-exp (e) (string-append "abort(" (unparse-expresion e) ")"))
      (new-exp (nombre campos exps)
               (string-append "new " (symbol->string nombre) " { "
                              (unir (map (lambda (f e)
                                           (string-append (symbol->string f) " = "
                                                          (unparse-expresion e)))
                                         campos exps)
                                    ", ")
                              " }"))
      (field-exp (e campo)
                 (string-append "field(" (unparse-expresion e) ", "
                                (symbol->string campo) ")")))))

;; unparse-decl : decl-registro -> string
(define unparse-decl
  (lambda (d)
    (cases decl-registro d
      (record-decl (nombre campos tipos)
                   (string-append "record " (symbol->string nombre) " { "
                                  (unparse-params campos tipos) " }")))))

;; unparse : programa -> string
;; Reconstruye el texto completo del programa, con sus registros.
(define unparse
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
                   (string-append
                    (unir (map unparse-decl decls) " ")
                    (if (null? decls) "" " ")
                    (unparse-expresion cuerpo))))))
;;; ==========================================================
;;; 4. TAD ambiente
;;; ==========================================================
;; Liga identificadores a valores. Su interfaz va aparte de la del almacén.
;;
;; Interfaz:
;;   (ambiente-vacio)                          -> ambiente sin ligaduras
;;   (ambiente-extendido ids vals amb)         -> amb más las ligaduras ids[i] = vals[i]
;;   (ambiente-recursivo nombres params cuerpos amb)
;;                                             -> amb más procedimientos que se ven a sí
;;                                                mismos (letrec, recursión simple y mutua)
;;   (apply-env amb id)                        -> valor ligado a id
;;
;; ids/nombres son listas de símbolos; vals, una lista de valores (sección 6);
;; params, una lista de listas de símbolos (una por procedimiento) y cuerpos,
;; una lista de expresiones.

(define-datatype ambiente ambiente?
  (ambiente-vacio)
  (ambiente-extendido
   (ids list?)
   (vals list?)
   (amb ambiente?))
  (ambiente-recursivo
   (nombres list?)
   (lista-params list?)
   (cuerpos list?)
   (amb ambiente?)))

;; Posición (desde 0) de id en la lista de símbolos, o #f si no está.
(define posicion-de
  (lambda (id ids)
    (letrec ((buscar (lambda (lst i)
                       (cond ((null? lst) #f)
                             ((eqv? (car lst) id) i)
                             (else (buscar (cdr lst) (+ i 1)))))))
      (buscar ids 0))))

;; Elemento en la posición i de la lista.
(define elemento-en
  (lambda (lst i)
    (if (= i 0)
        (car lst)
        (elemento-en (cdr lst) (- i 1)))))

;; En un ambiente recursivo no se guarda la clausura, sino sus partes: cada
;; vez que se busca el nombre se arma una clausura cuyo ambiente de creación
;; es el ambiente recursivo completo. Así el procedimiento se ve a sí mismo y
;; a los demás del mismo letrec.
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

;;; ==========================================================
;;; 5. TAD almacén
;;; ==========================================================
;; Liga referencias a valores, y lleva el registro que permite deshacer lo
;; que escribe un bloque atomic.
;;
;; Interfaz:
;;   (inicializar-almacen!)             -> almacén vacío, sin transacciones abiertas
;;   (almacen-reservar! v)              -> crea una celda con v y devuelve su referencia
;;   (almacen-leer ref)                 -> contenido de la celda ref
;;   (almacen-escribir! ref v)          -> reemplaza el contenido de la celda ref
;;   (almacen-abrir-transaccion!)       -> empieza a registrar las escrituras
;;   (almacen-confirmar-transaccion!)   -> las escrituras quedan; el registro pasa a
;;                                         la transacción padre o se descarta
;;   (almacen-revertir-transaccion!)    -> el almacén vuelve a como estaba al abrir
;;   (almacen-transacciones-abiertas)   -> cuántas transacciones hay abiertas
;;
;; Representación: the-almacen es una lista de valores y la referencia n es
;; la posición n de la lista. Nadie fuera de esta sección toca the-almacen
;; ni la pila de transacciones: todo pasa por las funciones de la interfaz.
;;
;; Qué anota una transacción. Al abrirse guarda el tamaño del almacén. En la
;; PRIMERA escritura de cada celda que ya existía al abrir, guarda el par
;; (referencia . valor que tenía la celda antes de esa escritura). Las
;; escrituras siguientes a la misma celda no se anotan: el valor de entrada
;; ya está guardado. Las celdas creadas adentro (posiciones >= tamaño) no se
;; anotan nunca: al revertir, el almacén se corta a su tamaño de entrada y
;; esas celdas desaparecen.

(define the-almacen 'sin-inicializar)

;; Una transacción abierta: el tamaño del almacén al abrirla y el registro
;; de valores anteriores, con la escritura más reciente primero.
(define-datatype transaccion transaccion?
  (una-transaccion
   (tamano integer?)
   (registro list?)))

;; Pila de transacciones abiertas, la más interna arriba.
(define pila-transacciones '())

(define inicializar-almacen!
  (lambda ()
    (begin
      (set! the-almacen '())
      (set! pila-transacciones '()))))

(define referencia-valida?
  (lambda (ref)
    (and (integer? ref)
         (>= ref 0)
         (< ref (length the-almacen)))))

;; Las celdas nuevas van al final, así que dentro de una transacción
;; siempre quedan en posiciones >= al tamaño que tenía el almacén al abrirla.
(define almacen-reservar!
  (lambda (v)
    (let ((ref (length the-almacen)))
      (begin
        (set! the-almacen (append the-almacen (list v)))
        ref))))

(define almacen-leer
  (lambda (ref)
    (if (referencia-valida? ref)
        (list-ref the-almacen ref)
        (eopl:error 'almacen-leer "Referencia invalida: ~s" ref))))

;; Devuelve una lista igual a lst, con v en la posición i.
(define reemplazar-en
  (lambda (lst i v)
    (if (= i 0)
        (cons v (cdr lst))
        (cons (car lst) (reemplazar-en (cdr lst) (- i 1) v)))))

;; Los primeros n elementos de lst.
(define primeros
  (lambda (lst n)
    (if (= n 0)
        '()
        (cons (car lst) (primeros (cdr lst) (- n 1))))))

;; Antes de escribir se anota el valor anterior (si toca) y después se
;; escribe. Así deref, que lee the-almacen, ve lo que la transacción escribió.
(define almacen-escribir!
  (lambda (ref v)
    (if (referencia-valida? ref)
        (begin
          (registrar-escritura! ref)
          (set! the-almacen (reemplazar-en the-almacen ref v)))
        (eopl:error 'almacen-escribir! "Referencia invalida: ~s" ref))))

;; Anota en la transacción más interna el valor que tiene ahora la celda ref,
;; si la celda ya existía al abrir la transacción y si es su primera
;; escritura en ella. Sin transacción abierta no hace nada.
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

(define almacen-transacciones-abiertas
  (lambda () (length pila-transacciones)))

(define almacen-abrir-transaccion!
  (lambda ()
    (set! pila-transacciones
          (cons (una-transaccion (length the-almacen) '())
                pila-transacciones))))

;; La transacción más interna, o error si no hay ninguna.
(define transaccion-actual
  (lambda (quien)
    (if (null? pila-transacciones)
        (eopl:error quien "no hay ninguna transaccion abierta")
        (car pila-transacciones))))

;; Confirmar: las escrituras ya están en the-almacen, así que solo se saca
;; la transacción de la pila. Si había una padre, hereda las anotaciones de
;; la hija que le sirven: las de celdas que existían cuando abrió la padre
;; y que la padre todavía no tenía anotadas. Para esas celdas el valor al
;; entrar a la hija es el mismo que al entrar a la padre, porque ninguna
;; escritura de la padre las había tocado. Sin padre, el registro se descarta.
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

;; Las anotaciones de la hija que la padre debe heredar, en el mismo orden.
(define heredables
  (lambda (registro-hija tamano-padre registro-padre)
    (cond ((null? registro-hija) '())
          ((or (>= (car (car registro-hija)) tamano-padre)
               (assv (car (car registro-hija)) registro-padre))
           (heredables (cdr registro-hija) tamano-padre registro-padre))
          (else (cons (car registro-hija)
                      (heredables (cdr registro-hija) tamano-padre registro-padre))))))

;; Revertir: cada celda anotada vuelve a su valor de entrada, empezando por
;; la escritura más reciente (orden inverso al de las escrituras); luego el
;; almacén se corta al tamaño que tenía al abrir, lo que descarta las celdas
;; creadas adentro. La restauración escribe directo en the-almacen para no
;; anotar nada nuevo.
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

;;; ==========================================================
;;; 6. Valores expresados
;;; ==========================================================
;; Un define-datatype con los valores del lenguaje y valor->texto, que es
;; lo que imprime correr.
;;
;; valor-referencia guarda la referencia tal como la entregue el almacén
;; (sección 5); aquí no se inspecciona, solo se imprime.
;; valor-clausura guarda los parámetros (lista de símbolos), el cuerpo (una
;; expresión) y el ambiente en que se creó el procedimiento.
;; valor-registro guarda el nombre del registro, sus campos en el orden de
;; la declaración y los valores en ese mismo orden. Un registro es
;; inmutable: lo mutable es la celda que guarde en un campo de tipo ref.

(define cualquier-cosa? (lambda (x) #t))

(define-datatype valor valor?
  (valor-entero (n integer?))
  (valor-flotante (x real?))
  (valor-cadena (s string?))
  (valor-caracter (c char?))
  (valor-booleano (b boolean?))
  (valor-unit)
  (valor-referencia (ref cualquier-cosa?))
  (valor-clausura
   (params list?)
   (cuerpo cualquier-cosa?)
   (amb ambiente?))
  (valor-registro
   (nombre symbol?)
   (campos list?)
   (vals list?)))

;; Texto de cualquier valor. Las cadenas y los caracteres salen tal cual, sin
;; comillas; unit sale como "unit".
(define valor->texto
  (lambda (v)
    (cases valor v
      (valor-entero (n) (number->string n))
      (valor-flotante (x) (number->string x))
      (valor-cadena (s) s)
      (valor-caracter (c) (list->string (list c)))
      (valor-booleano (b) (if b "true" "false"))
      (valor-unit () "unit")
      (valor-referencia (r)
        (if (number? r)
            (string-append "<ref " (number->string r) ">")
            "<ref>"))
      (valor-clausura (params cuerpo amb) "<procedimiento>")
      (valor-registro (nombre campos vals)
        (string-append (symbol->string nombre) " { "
                       (unir (map (lambda (c v)
                                    (string-append (symbol->string c) " = "
                                                   (valor->texto v)))
                                  campos vals)
                             ", ")
                       " }")))))

;;; ==========================================================
;;; 7. Chequeador de tipos (segunda entrega)
;;; ==========================================================

;; ---- Registros declarados ---------------------------------------------
;;
;; Las declaraciones record del programa. Las consultan el chequeador (para
;; los tipos de los campos) y eval-new y eval-field (para los nombres). El
;; nombre de un registro es también un tipo: named-type.
;;
;; Interfaz:
;;   (declarar-registros! decls)          -> fija las declaraciones del programa
;;   (registro-declarado? nombre)         -> #t si hay un record con ese nombre
;;   (campos-de-registro nombre quien)    -> campos en orden de declaración
;;   (tipos-de-registro nombre quien)     -> tipos de esos campos, en el mismo orden

(define registros-declarados '())

(define declarar-registros!
  (lambda (decls) (set! registros-declarados decls)))

;; La declaración del registro, o #f si no existe.
(define buscar-registro
  (lambda (nombre decls)
    (if (null? decls)
        #f
        (cases decl-registro (car decls)
          (record-decl (n campos tipos)
            (if (eqv? n nombre)
                (car decls)
                (buscar-registro nombre (cdr decls))))))))

(define registro-declarado?
  (lambda (nombre)
    (if (buscar-registro nombre registros-declarados) #t #f)))

(define declaracion-de
  (lambda (nombre quien)
    (let ((d (buscar-registro nombre registros-declarados)))
      (if d
          d
          (eopl:error quien "el registro ~s no esta declarado" nombre)))))

(define campos-de-registro
  (lambda (nombre quien)
    (cases decl-registro (declaracion-de nombre quien)
      (record-decl (n campos tipos) campos))))

(define tipos-de-registro
  (lambda (nombre quien)
    (cases decl-registro (declaracion-de nombre quien)
      (record-decl (n campos tipos) tipos))))

;; El primer elemento repetido de la lista de símbolos, o #f.
(define primer-repetido
  (lambda (ids)
    (cond ((null? ids) #f)
          ((memv (car ids) (cdr ids)) (car ids))
          (else (primer-repetido (cdr ids))))))

;; Una construcción new da todos los campos declarados, ninguno de más y
;; ninguno dos veces. La usan el chequeador y eval-new.
(define verificar-campos
  (lambda (quien nombre declarados dados)
    (let ((repetido (primer-repetido dados))
          (sobrante (primero-que-no-esta dados declarados))
          (faltante (primero-que-no-esta declarados dados)))
      (cond (repetido (eopl:error quien "el campo ~s aparece dos veces en ~s"
                                  repetido nombre))
            (sobrante (eopl:error quien "el registro ~s no declara el campo ~s"
                                  nombre sobrante))
            (faltante (eopl:error quien "al registro ~s le falta el campo ~s"
                                  nombre faltante))
            (else #t)))))

;; El primer símbolo de ids que no está en otros, o #f.
(define primero-que-no-esta
  (lambda (ids otros)
    (cond ((null? ids) #f)
          ((memv (car ids) otros) (primero-que-no-esta (cdr ids) otros))
          (else (car ids)))))

;; ---- Tipos --------------------------------------------------------------
;;
;; El chequeador usa el mismo datatype tipo que genera la gramática
;; (int-type, ref-type, proc-type, named-type...): lo que el programador
;; escribe y lo que el chequeador compara son la misma estructura, porque
;; en TxLang-UV todo tipo se declara y no hay variables de tipo.
;;
;; Le agrega un tipo interno que nadie puede escribir: sin-retorno, el tipo
;; de abort(E). De esa expresión no se regresa, así que es compatible con
;; cualquier tipo esperado. Se representa como un named-type cuyo nombre,
;; <sin-retorno>, no puede ser un identificador porque empieza con <.

(define tipo-sin-retorno (named-type '<sin-retorno>))

(define sin-retorno?
  (lambda (t)
    (cases tipo t
      (named-type (n) (eqv? n '<sin-retorno>))
      (else #f))))

;; tipo->texto : tipo -> string. Es el unparse del tipo: "int", "ref(bool)",
;; "(int, bool -> int)".
(define tipo->texto unparse-tipo)

;; Clase de un tipo, para comparar sin bajar a sus componentes.
(define etiqueta-tipo
  (lambda (t)
    (cases tipo t
      (int-type () 'int)
      (float-type () 'float)
      (bool-type () 'bool)
      (string-type () 'string)
      (char-type () 'char)
      (unit-type () 'unit)
      (ref-type (interno) 'ref)
      (proc-type (args res) 'proc)
      (named-type (n) 'registro))))

;; tipos-iguales? : tipo x tipo -> bool
;; Igualdad estructural; sin-retorno es igual a cualquier tipo.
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

;; exigir-tipo : tipo x tipo x simbolo -> #t, o error con lo que se
;; esperaba y lo que se encontró.
(define exigir-tipo
  (lambda (esperado encontrado quien)
    (if (tipos-iguales? esperado encontrado)
        #t
        (eopl:error quien "se esperaba ~a y se encontró ~a"
                    (tipo->texto esperado) (tipo->texto encontrado)))))

;; unir-tipos : el tipo común de dos ramas. Si una es sin-retorno, vale el
;; de la otra; si no, deben ser iguales.
(define unir-tipos
  (lambda (t1 t2 quien)
    (cond ((sin-retorno? t1) t2)
          ((sin-retorno? t2) t1)
          (else (begin (exigir-tipo t1 t2 quien) t1)))))

;; Un named-type debe nombrar un registro declarado; se revisa adentro de
;; ref y de los tipos de procedimiento.
(define verificar-tipo-valido
  (lambda (t)
    (cases tipo t
      (ref-type (interno) (verificar-tipo-valido interno))
      (proc-type (args res)
        (begin
          (for-each verificar-tipo-valido args)
          (verificar-tipo-valido res)))
      (named-type (n)
        (if (registro-declarado? n)
            #t
            (eopl:error 'tipos "el tipo ~s no esta declarado" n)))
      (else #t))))

;; Los identificadores ligados juntos (let, parámetros, letrec) no se repiten.
(define verificar-sin-repetidos
  (lambda (ids quien)
    (let ((r (primer-repetido ids)))
      (if r
          (eopl:error quien "el identificador ~s aparece dos veces" r)
          #t))))

;; ---- Ambiente de tipos --------------------------------------------------
;; Liga identificadores a tipos, como el ambiente de la sección 4 los liga a
;; valores. No hace falta una variante recursiva: letrec conoce el tipo de
;; sus procedimientos antes de chequear los cuerpos, así que le basta con
;; extender el ambiente con esos tipos.

(define-datatype ambiente-tipos ambiente-tipos?
  (amb-tipos-vacio)
  (amb-tipos-extendido
   (ids list?)
   (tipos list?)
   (amb ambiente-tipos?)))

(define buscar-tipo
  (lambda (tenv id)
    (cases ambiente-tipos tenv
      (amb-tipos-vacio ()
        (eopl:error 'tipos "la variable ~s no esta declarada" id))
      (amb-tipos-extendido (ids tipos resto)
        (let ((pos (posicion-de id ids)))
          (if pos
              (elemento-en tipos pos)
              (buscar-tipo resto id)))))))

;; ---- Reglas de tipo de las primitivas ------------------------------------
;; La aridad sale de la misma tabla que usa el intérprete (sección 8).

;; Cada operando debe ser de una de las clases permitidas; el mensaje dice
;; cuáles se esperaban.
(define exigir-clase
  (lambda (op t clases texto-esperado)
    (if (or (sin-retorno? t) (memv (etiqueta-tipo t) clases))
        #t
        (eopl:error op "se esperaba ~a y se encontró ~a" texto-esperado (tipo->texto t)))))

;; Las aritméticas y las relacionales: cada operando es numérico y los dos
;; son del mismo tipo. Devuelve ese tipo.
(define tipo-numerico
  (lambda (op t1 t2)
    (begin
      (exigir-clase op t1 '(int float) "int o float")
      (exigir-clase op t2 '(int float) "int o float")
      (unir-tipos t1 t2 op))))

;; == y != : los dos operandos del mismo tipo, y ese tipo es int, float,
;; string, char o bool.
(define tipo-comparable
  (lambda (op t1 t2)
    (let ((texto "int, float, string, char o bool")
          (clases '(int float string char bool)))
      (begin
        (exigir-clase op t1 clases texto)
        (exigir-clase op t2 clases texto)
        (unir-tipos t1 t2 op)))))

;; tipo-de-primitiva : simbolo x lista de tipo -> tipo
(define tipo-de-primitiva
  (lambda (op tipos)
    (if (not (= (length tipos) (aridad-primitiva op)))
        (eopl:error op "requiere ~s operando(s) y llegaron ~s"
                    (aridad-primitiva op) (length tipos))
        (cond
          ((memv op '(+ - * /)) (tipo-numerico op (car tipos) (cadr tipos)))
          ((eqv? op '%)
           (begin
             (exigir-tipo (int-type) (car tipos) '%)
             (exigir-tipo (int-type) (cadr tipos) '%)
             (int-type)))
          ((memv op '(> < >= <=))
           (begin (tipo-numerico op (car tipos) (cadr tipos)) (bool-type)))
          ((memv op '(== !=))
           (begin (tipo-comparable op (car tipos) (cadr tipos)) (bool-type)))
          ((memv op '(and or))
           (begin
             (exigir-tipo (bool-type) (car tipos) op)
             (exigir-tipo (bool-type) (cadr tipos) op)
             (bool-type)))
          ((eqv? op 'not)
           (begin (exigir-tipo (bool-type) (car tipos) 'not) (bool-type)))
          ((eqv? op 'concat)
           (begin
             (exigir-tipo (string-type) (car tipos) 'concat)
             (exigir-tipo (string-type) (cadr tipos) 'concat)
             (string-type)))
          ((eqv? op 'length)
           (begin (exigir-tipo (string-type) (car tipos) 'length) (int-type)))
          ((eqv? op 'to-string) (string-type))
          ((eqv? op 'to-number)
           (begin (exigir-tipo (string-type) (car tipos) 'to-number) (int-type)))
          ((eqv? op 'print) (unit-type))
          (else (eopl:error 'tipos "primitiva desconocida ~s" op))))))

;; ---- tipo-de: el tipo de cada expresión --------------------------------

;; Tipos de una lista de expresiones, de izquierda a derecha, para que el
;; primer error que se reporte sea el primero del texto.
(define tipos-de-lista
  (lambda (exps tenv)
    (if (null? exps)
        '()
        (let ((t (tipo-de (car exps) tenv)))
          (cons t (tipos-de-lista (cdr exps) tenv))))))

;; tipo-de : expresion x ambiente-tipos -> tipo
(define tipo-de
  (lambda (exp tenv)
    (cases expresion exp
      (lit-exp (n) (int-type))
      (float-exp (x) (float-type))
      (string-exp (s) (string-type))
      (char-exp (c) (char-type))
      (true-exp () (bool-type))
      (false-exp () (bool-type))
      (unit-exp () (unit-type))
      (var-exp (id) (buscar-tipo tenv id))
      (let-exp (ids exps cuerpo)
        (begin
          (verificar-sin-repetidos ids 'let)
          (let ((tipos (tipos-de-lista exps tenv)))
            (tipo-de cuerpo (amb-tipos-extendido ids tipos tenv)))))
      (ref-exp (e) (ref-type (tipo-de e tenv)))
      (deref-exp (e) (contenido-de-ref (tipo-de e tenv) 'deref))
      (set-exp (destino valor-exp)
        (let ((contenido (contenido-de-ref (tipo-de destino tenv) 'set)))
          (begin
            (exigir-tipo contenido (tipo-de valor-exp tenv) 'set)
            (unit-type))))
      (begin-exp (primera resto)
        (ultimo (tipos-de-lista (cons primera resto) tenv)))
      (if-exp (prueba rama elif-pruebas elif-ramas sino)
        (tipo-de-if (cons prueba elif-pruebas) (cons rama elif-ramas) sino tenv))
      (while-exp (prueba cuerpo)
        (begin
          (exigir-tipo (bool-type) (tipo-de prueba tenv) 'while)
          (tipo-de cuerpo tenv)
          (unit-type)))
      (prim-exp (prim exps)
        (tipo-de-primitiva (primitiva->simbolo prim) (tipos-de-lista exps tenv)))
      (proc-exp (ids tipos cuerpo)
        (begin
          (verificar-sin-repetidos ids 'proc)
          (for-each verificar-tipo-valido tipos)
          (proc-type tipos (tipo-de cuerpo (amb-tipos-extendido ids tipos tenv)))))
      (apply-exp (operador operandos)
        (tipo-de-apply (tipo-de operador tenv) (tipos-de-lista operandos tenv)))
      (letrec-exp (tipos-res nombres idss tiposs cuerpos cuerpo)
        (tipo-de-letrec tipos-res nombres idss tiposs cuerpos cuerpo tenv))
      (atomic-exp (cuerpo var manejador)
        (let ((t-cuerpo (tipo-de cuerpo tenv))
              (t-manejador (tipo-de manejador
                                    (amb-tipos-extendido (list var)
                                                         (list (string-type))
                                                         tenv))))
          (unir-tipos t-cuerpo t-manejador 'atomic)))
      (abort-exp (e)
        (begin
          (exigir-tipo (string-type) (tipo-de e tenv) 'abort)
          tipo-sin-retorno))
      (new-exp (nombre campos exps)
        (tipo-de-new nombre campos (tipos-de-lista exps tenv)))
      (field-exp (e campo)
        (tipo-de-field (tipo-de e tenv) campo)))))

(define ultimo
  (lambda (lst)
    (if (null? (cdr lst)) (car lst) (ultimo (cdr lst)))))

;; deref y set: el tipo debe ser ref(T); devuelve T.
(define contenido-de-ref
  (lambda (t quien)
    (if (sin-retorno? t)
        tipo-sin-retorno
        (cases tipo t
          (ref-type (interno) interno)
          (else (eopl:error quien "se esperaba ref(T) y se encontró ~a"
                            (tipo->texto t)))))))

;; if: cada prueba es bool y todas las ramas, el else incluido, tienen el
;; mismo tipo, que es el del condicional.
(define tipo-de-if
  (lambda (pruebas ramas sino tenv)
    (begin
      (for-each (lambda (p) (exigir-tipo (bool-type) (tipo-de p tenv) 'if))
                pruebas)
      (unir-lista (tipos-de-lista (append ramas (list sino)) tenv) 'if))))

(define unir-lista
  (lambda (tipos quien)
    (if (null? (cdr tipos))
        (car tipos)
        (unir-tipos (car tipos) (unir-lista (cdr tipos) quien) quien))))

;; apply: el operador es un procedimiento, recibe tantos argumentos como
;; parámetros tiene y cada uno del tipo de su parámetro.
(define tipo-de-apply
  (lambda (t-op t-args)
    (if (sin-retorno? t-op)
        tipo-sin-retorno
        (cases tipo t-op
          (proc-type (t-params t-res)
            (if (= (length t-params) (length t-args))
                (begin
                  (comparar-argumentos t-params t-args 1)
                  t-res)
                (eopl:error 'apply "se esperaban ~s argumentos y llegaron ~s"
                            (length t-params) (length t-args))))
          (else (eopl:error 'apply "se esperaba un procedimiento y se encontró ~a"
                            (tipo->texto t-op)))))))

(define comparar-argumentos
  (lambda (t-params t-args i)
    (if (null? t-params)
        #t
        (if (tipos-iguales? (car t-params) (car t-args))
            (comparar-argumentos (cdr t-params) (cdr t-args) (+ i 1))
            (eopl:error 'apply "argumento ~s: se esperaba ~a y se encontró ~a"
                        i (tipo->texto (car t-params)) (tipo->texto (car t-args)))))))

;; letrec: el tipo declarado de cada procedimiento entra al ambiente antes
;; de chequear los cuerpos, y eso permite la recursión simple y la mutua.
;; Cada cuerpo debe tener el tipo de retorno declarado.
(define tipo-de-letrec
  (lambda (tipos-res nombres idss tiposs cuerpos cuerpo tenv)
    (begin
      (verificar-sin-repetidos nombres 'letrec)
      (for-each verificar-tipo-valido tipos-res)
      (for-each (lambda (tipos) (for-each verificar-tipo-valido tipos)) tiposs)
      (let ((tenv-rec (amb-tipos-extendido
                       nombres
                       (map (lambda (tipos t-res) (proc-type tipos t-res))
                            tiposs tipos-res)
                       tenv)))
        (begin
          (for-each
           (lambda (nombre ids tipos cuerpo-proc t-res)
             (begin
               (verificar-sin-repetidos ids 'letrec)
               (let ((t-cuerpo (tipo-de cuerpo-proc
                                        (amb-tipos-extendido ids tipos tenv-rec))))
                 (if (tipos-iguales? t-res t-cuerpo)
                     #t
                     (eopl:error 'letrec "~s declara ~a y su cuerpo es ~a"
                                 nombre (tipo->texto t-res) (tipo->texto t-cuerpo))))))
           nombres idss tiposs cuerpos tipos-res)
          (tipo-de cuerpo tenv-rec))))))

;; new: el registro existe, están todos sus campos, sin sobrantes ni
;; repetidos, y cada uno tiene el tipo declarado.
(define tipo-de-new
  (lambda (nombre campos t-exps)
    (let ((declarados (campos-de-registro nombre 'new))
          (t-declarados (tipos-de-registro nombre 'new)))
      (begin
        (verificar-campos 'new nombre declarados campos)
        (for-each
         (lambda (campo t)
           (let ((esperado (elemento-en t-declarados (posicion-de campo declarados))))
             (if (tipos-iguales? esperado t)
                 #t
                 (eopl:error 'new "campo ~s de ~s: se esperaba ~a y se encontró ~a"
                             campo nombre (tipo->texto esperado) (tipo->texto t)))))
         campos t-exps)
        (named-type nombre)))))

;; field: la expresión es de un tipo registro que declara el campo.
(define tipo-de-field
  (lambda (t campo)
    (if (sin-retorno? t)
        tipo-sin-retorno
        (cases tipo t
          (named-type (nombre)
            (let ((pos (posicion-de campo (campos-de-registro nombre 'field))))
              (if pos
                  (elemento-en (tipos-de-registro nombre 'field) pos)
                  (eopl:error 'field "el registro ~s no tiene el campo ~s"
                              nombre campo))))
          (else (eopl:error 'field "se esperaba un registro y se encontró ~a"
                            (tipo->texto t)))))))

;; ---- Chequeo del programa ---------------------------------------------

;; Las declaraciones: nombres de registro distintos, campos sin repetir y
;; tipos de campo que existan (un campo puede ser de otro registro).
(define verificar-declaraciones
  (lambda (decls)
    (begin
      (verificar-sin-repetidos
       (map (lambda (d) (cases decl-registro d (record-decl (n campos tipos) n)))
            decls)
       'record)
      (for-each
       (lambda (d)
         (cases decl-registro d
           (record-decl (n campos tipos)
             (begin
               (verificar-sin-repetidos campos 'record)
               (for-each verificar-tipo-valido tipos)))))
       decls))))

;; tipo-de-programa : programa -> tipo
(define tipo-de-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (begin
          (declarar-registros! decls)
          (verificar-declaraciones decls)
          (tipo-de cuerpo (amb-tipos-vacio)))))))

;; Recibe el programa y lo devuelve si está bien tipado; si no, aborta con
;; eopl:error antes de que se evalúe.
(define chequear-programa
  (lambda (pgm)
    (begin
      (tipo-de-programa pgm)
      pgm)))

;; Tipo del programa, escrito como texto: "int", "ref(bool)", "(int -> int)".
(define tipo-del-programa
  (lambda (texto)
    (tipo->texto (tipo-de-programa (scan&parse texto)))))


;;; ==========================================================
;;; 8. Interpretador
;;; ==========================================================

;; value-of: cada variante llama a su función auxiliar con las piezas del
;; árbol ya separadas. Los literales y las variables se resuelven aquí mismo.
;; Las funciones de let, proc, apply y letrec (Juan); ref, deref, set, begin,
;; if, while y las primitivas (Carlos, entrega 1); atomic, abort, new y field
;; (Carlos, entrega 2) son las de abajo.
(define value-of
  (lambda (exp amb)
    (cases expresion exp
      (lit-exp (n) (valor-entero n))
      (float-exp (x) (valor-flotante x))
      (string-exp (s) (valor-cadena (substring s 1 (- (string-length s) 1))))
      (char-exp (c) (valor-caracter (string-ref c 1)))
      (true-exp () (valor-booleano #t))
      (false-exp () (valor-booleano #f))
      (unit-exp () (valor-unit))
      (var-exp (id) (apply-env amb id))
      (let-exp (ids exps cuerpo) (eval-let ids exps cuerpo amb))
      (ref-exp (e) (eval-ref e amb))
      (deref-exp (e) (eval-deref e amb))
      (set-exp (destino valor-exp) (eval-set destino valor-exp amb))
      (begin-exp (primera resto) (eval-begin (cons primera resto) amb))
      (if-exp (prueba rama elif-pruebas elif-ramas sino)
              (eval-if (cons prueba elif-pruebas) (cons rama elif-ramas) sino amb))
      (while-exp (prueba cuerpo) (eval-while prueba cuerpo amb))
      (prim-exp (prim exps) (eval-prim (primitiva->simbolo prim) exps amb))
      (proc-exp (ids tipos cuerpo) (eval-proc ids cuerpo amb))
      (apply-exp (operador operandos) (eval-apply operador operandos amb))
      (letrec-exp (tipos-res nombres idss tiposs cuerpos cuerpo)
                  (eval-letrec nombres idss cuerpos cuerpo amb))
      (atomic-exp (cuerpo var manejador) (eval-atomic cuerpo var manejador amb))
      (abort-exp (e) (eval-abort e amb))
      (new-exp (nombre campos exps) (eval-new nombre campos exps amb))
      (field-exp (e campo) (eval-field e campo amb)))))

;; ---- atomic y abort (Carlos) ------------------------------------------
;;
;; abort tiene que salir de lo que esté evaluando, por profundo que sea, y
;; volver al atomic más interno. Eso es una salida no local, y en EOPL se
;; hace con continuaciones (capítulo 5): al entrar al bloque se captura con
;; call-with-current-continuation el punto al que el bloque devuelve su
;; resultado; abort invoca esa continuación con el mensaje.
;;
;; pila-salidas guarda una continuación por cada atomic abierto, la del más
;; interno arriba, y crece y decrece junto con la pila de transacciones del
;; almacén: cada atomic abre una transacción y empuja una salida, y al
;; terminar (bien o abortando) saca las dos.

;; Lo que devuelve el cuerpo de un atomic: terminó con un valor, o abortó
;; con un mensaje.
(define-datatype resultado-atomic resultado-atomic?
  (termino (v valor?))
  (aborto (mensaje string?)))

(define pila-salidas '())

(define inicializar-salidas!
  (lambda () (set! pila-salidas '())))

;; atomic cuerpo onfail (var) manejador end
;; 1. Abre la transacción y registra la salida.
;; 2. Evalúa el cuerpo. Si termina, la continuación recibe (termino v);
;;    si el cuerpo evalúa abort, la recibe (aborto mensaje).
;; 3. Saca la salida. Con termino, confirma y el bloque vale v. Con aborto,
;;    revierte y evalúa el manejador con var ligado al mensaje. El
;;    manejador corre ya fuera de esta transacción, así que un abort dentro
;;    de él lo atrapa el atomic padre.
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

;; abort(E): E debe ser una cadena. Salta al atomic más interno; fuera de
;; todo atomic detiene el programa con un error.
(define eval-abort
  (lambda (e amb)
    (let ((mensaje (cadena-de (value-of e amb) 'abort)))
      (if (null? pila-salidas)
          (eopl:error 'abort "abort fuera de un bloque atomic: ~a" mensaje)
          ((car pila-salidas) (aborto mensaje))))))

;; ---- Registros: new y field (Carlos) ---------------------------------

;; new R { c1 = e1, ..., cn = en }: verifica los campos contra la
;; declaración, evalúa las expresiones de izquierda a derecha en el orden en
;; que están escritas y guarda los valores en el orden de la declaración.
(define eval-new
  (lambda (nombre campos exps amb)
    (let ((declarados (campos-de-registro nombre 'new)))
      (begin
        (verificar-campos 'new nombre declarados campos)
        (let ((vals (evaluar-lista exps amb)))
          (valor-registro nombre
                          declarados
                          (map (lambda (c) (elemento-en vals (posicion-de c campos)))
                               declarados)))))))

;; field(E, c): E debe evaluar a un registro que tenga el campo c.
(define eval-field
  (lambda (e campo amb)
    (let ((v (value-of e amb)))
      (cases valor v
        (valor-registro (nombre campos vals)
          (let ((pos (posicion-de campo campos)))
            (if pos
                (elemento-en vals pos)
                (eopl:error 'field "el registro ~s no tiene el campo ~s"
                            nombre campo))))
        (else (eopl:error 'field "~a no es un registro" (valor->texto v)))))))

;; Funciones auxiliares de value-of para let, proc, apply y letrec. Reciben
;; las piezas del árbol ya separadas, así que no dependen de cómo se llamen
;; las variantes de la gramática. Para conectarlas, cada cláusula de value-of
;; las llama con los campos de su variante, por ejemplo:
;;
;;   (var-exp (id) (apply-env amb id))
;;   (let-exp (ids exps cuerpo) (eval-let ids exps cuerpo amb))
;;   (proc-exp (params cuerpo) (eval-proc params cuerpo amb))
;;   (apply-exp (operador operandos) (eval-apply operador operandos amb))
;;   (letrec-exp (nombres lista-params cuerpos cuerpo)
;;     (eval-letrec nombres lista-params cuerpos cuerpo amb))
;;
;; params y lista-params son listas de símbolos: si la gramática lleva tipos
;; en los parámetros, se separan los identificadores antes de llamar.

;; Evalúa las expresiones de izquierda a derecha, todas en amb, y devuelve la
;; lista de valores. El orden importa porque una expresión puede escribir en
;; el almacén o imprimir.
(define evaluar-lista
  (lambda (exps amb)
    (if (null? exps)
        '()
        (let ((v (value-of (car exps) amb)))
          (cons v (evaluar-lista (cdr exps) amb))))))

;; let: todas las ligaduras se evalúan en el ambiente exterior, así que una
;; no ve a las otras. Solo el cuerpo ve las variables nuevas.
(define eval-let
  (lambda (ids exps cuerpo amb)
    (let ((vals (evaluar-lista exps amb)))
      (value-of cuerpo (ambiente-extendido ids vals amb)))))

;; proc: la clausura guarda el ambiente en que se crea (alcance léxico).
(define eval-proc
  (lambda (params cuerpo amb)
    (valor-clausura params cuerpo amb)))

(define es-clausura?
  (lambda (v)
    (cases valor v
      (valor-clausura (params cuerpo amb) #t)
      (else #f))))

;; Aplica una clausura a valores ya evaluados: el cuerpo corre en el ambiente
;; de creación extendido con los parámetros, no en el de quien llama.
(define aplicar-clausura
  (lambda (clausura args)
    (cases valor clausura
      (valor-clausura (params cuerpo amb-creacion)
        (if (= (length params) (length args))
            (value-of cuerpo (ambiente-extendido params args amb-creacion))
            (eopl:error 'apply
                        "La cantidad de argumentos no coincide: se esperaban ~s y llegaron ~s"
                        (length params) (length args))))
      (else
       (eopl:error 'apply "No se puede aplicar ~a: no es un procedimiento"
                   (valor->texto clausura))))))

;; apply: evalúa el operador y exige que sea una clausura antes de tocar los
;; operandos; luego evalúa los operandos de izquierda a derecha y aplica.
(define eval-apply
  (lambda (operador operandos amb)
    (let ((proc (value-of operador amb)))
      (if (es-clausura? proc)
          (aplicar-clausura proc (evaluar-lista operandos amb))
          (eopl:error 'apply "No se puede aplicar ~a: no es un procedimiento"
                      (valor->texto proc))))))

;; letrec: el cuerpo corre en un ambiente recursivo, donde los nombres ligan
;; procedimientos que se ven a sí mismos y entre sí (recursión mutua).
(define eval-letrec
  (lambda (nombres lista-params cuerpos cuerpo-letrec amb)
    (value-of cuerpo-letrec
              (ambiente-recursivo nombres lista-params cuerpos amb))))

;; ---- ref, deref y set (Carlos) ----------------------------------------

;; Extrae el número de la referencia o aborta si el valor no es una referencia.
(define referencia-de
  (lambda (v quien)
    (cases valor v
      (valor-referencia (r) r)
      (else (eopl:error quien "~a no es una referencia" (valor->texto v))))))

;; ref(E): evalúa E, reserva una celda con ese valor y devuelve la referencia.
(define eval-ref
  (lambda (exp amb)
    (let ((v (value-of exp amb)))
      (valor-referencia (almacen-reservar! v)))))

;; Con el valor ya evaluado
(define deref-valor
  (lambda (vref)
    (almacen-leer (referencia-de vref 'deref))))

(define set-valor!
  (lambda (vref v)
    (begin
      (almacen-escribir! (referencia-de vref 'set) v)
      (valor-unit))))

;; deref(E): E debe evaluar a una referencia.
(define eval-deref
  (lambda (exp amb)
    (deref-valor (value-of exp amb))))

;; set E1 := E2: primero E1 y luego E2 (izquierda a derecha); devuelve unit.
(define eval-set
  (lambda (exp-ref exp-val amb)
    (let ((vref (value-of exp-ref amb)))
      (let ((v (value-of exp-val amb)))
        (set-valor! vref v)))))

;; ---- begin, if y while (Carlos) ---------------------------------------

;; Extrae el booleano o aborta. Lo usan if, while y las primitivas booleanas.
(define booleano-de
  (lambda (v quien)
    (cases valor v
      (valor-booleano (b) b)
      (else (eopl:error quien "se esperaba un booleano y llego ~a"
                        (valor->texto v))))))

;; begin: evalúa de izquierda a derecha y devuelve el último valor.
;; La gramática exige al menos una expresión.
(define eval-begin
  (lambda (exps amb)
    (let ((v (value-of (car exps) amb)))
      (if (null? (cdr exps))
          v
          (eval-begin (cdr exps) amb)))))

;; if / elif / else. pruebas y ramas son listas paralelas: la primera
;; prueba con su rama, luego cada elif con la suya. Solo se evalúa la rama
;; elegida, y cada prueba debe ser booleana.
(define eval-if
  (lambda (pruebas ramas sino amb)
    (if (null? pruebas)
        (value-of sino amb)
        (if (booleano-de (value-of (car pruebas) amb) 'if)
            (value-of (car ramas) amb)
            (eval-if (cdr pruebas) (cdr ramas) sino amb)))))

;; while: mientras la condición sea verdadera evalúa el cuerpo. Devuelve unit.
(define eval-while
  (lambda (prueba cuerpo amb)
    (if (booleano-de (value-of prueba amb) 'while)
        (begin
          (value-of cuerpo amb)
          (eval-while prueba cuerpo amb))
        (valor-unit))))


;; ---- Primitivas (Carlos) ----------------------------------------------
;;
;; Aridad fija. Cada primitiva recibe exactamente la cantidad de operandos
;; que dicen sus reglas de tipo (sección 7): dos para las aritméticas, las
;; relacionales, and, or y concat; uno para not, length, to-string,
;; to-number y print. La tabla aridad-primitiva es la única fuente de ese
;; dato: la consultan aplicar-primitiva y el chequeador de tipos, así que
;; el intérprete y las reglas de tipo no pueden contradecirse.
;;
;; and y or no hacen cortocircuito: son primitivas, y eval-prim evalúa
;; todos los operandos de izquierda a derecha antes de aplicarlas.

(define primitivas-unarias '(not length to-string to-number print))

;; aridad-primitiva : simbolo -> numero
(define aridad-primitiva
  (lambda (op)
    (if (memv op primitivas-unarias) 1 2)))

;; verificar-aridad : simbolo x lista de valor -> #t, o error
(define verificar-aridad
  (lambda (op args)
    (if (= (length args) (aridad-primitiva op))
        #t
        (eopl:error op "requiere ~s operando(s) y llegaron ~s"
                    (aridad-primitiva op) (length args)))))

;; ---- numéricas ----

;; 'entero, 'flotante o #f si el valor no es un número.
(define clase-numerica
  (lambda (v)
    (cases valor v
      (valor-entero (n) 'entero)
      (valor-flotante (x) 'flotante)
      (else #f))))

(define clase-de
  (lambda (op v)
    (let ((c (clase-numerica v)))
      (if c
          c
          (eopl:error op "~a no es un numero" (valor->texto v))))))

;; Los dos operandos deben ser de la misma clase numérica; devuelve la clase.
(define misma-clase
  (lambda (op a b)
    (let ((clase (clase-de op a)))
      (if (eqv? (clase-numerica b) clase)
          clase
          (eopl:error op
                      "los operandos deben ser numericos del mismo tipo y llego ~a"
                      (valor->texto b))))))

(define numero-crudo
  (lambda (v)
    (cases valor v
      (valor-entero (n) n)
      (valor-flotante (x) x)
      (else (eopl:error 'numero-crudo "~a no es un numero" (valor->texto v))))))

(define construir-numero
  (lambda (clase n)
    (if (eqv? clase 'entero)
        (valor-entero n)
        (valor-flotante n))))

;; Entre enteros / es la división entera (quotient) y % solo acepta enteros.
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

;; ---- relacionales ----

(define comparar-numeros
  (lambda (op a b)
    (begin
      (misma-clase op a b)
      (let ((x (numero-crudo a))
            (y (numero-crudo b)))
        (valor-booleano
         (cond ((eqv? op '>) (> x y))
               ((eqv? op '<) (< x y))
               ((eqv? op '>=) (>= x y))
               (else (<= x y))))))))

;; == y != comparan valores de la misma clase: números, cadenas,
;; caracteres o booleanos.
(define comparable
  (lambda (op v)
    (cases valor v
      (valor-entero (n) (cons 'entero n))
      (valor-flotante (x) (cons 'flotante x))
      (valor-cadena (s) (cons 'cadena s))
      (valor-caracter (c) (cons 'caracter c))
      (valor-booleano (b) (cons 'booleano b))
      (else (eopl:error op "no se puede comparar ~a" (valor->texto v))))))

(define comparar-igualdad
  (lambda (op a b)
    (let ((x (comparable op a))
          (y (comparable op b)))
      (if (eqv? (car x) (car y))
          (valor-booleano (if (eqv? op '==)
                              (equal? (cdr x) (cdr y))
                              (not (equal? (cdr x) (cdr y)))))
          (eopl:error op "no se pueden comparar valores de distinto tipo: ~a y ~a"
                      (valor->texto a)
                      (valor->texto b))))))

;; ---- booleanas ----

;; Revisa los dos operandos antes de combinarlos, para que un segundo
;; operando no booleano siempre se reporte.
(define operar-booleana
  (lambda (op a b)
    (let ((x (booleano-de a op))
          (y (booleano-de b op)))
      (valor-booleano (if (eqv? op 'and)
                          (and x y)
                          (or x y))))))

;; ---- cadenas, conversión y print ----

(define cadena-de
  (lambda (v quien)
    (cases valor v
      (valor-cadena (s) s)
      (else (eopl:error quien "se esperaba una cadena y llego ~a"
                        (valor->texto v))))))

;; to-number : string -> int. El tipo de la conversión tiene que conocerse
;; antes de ejecutar, así que solo acepta textos que representen enteros.
(define texto->numero
  (lambda (s)
    (let ((n (string->number s)))
      (if (and n (integer? n) (exact? n))
          (valor-entero n)
          (eopl:error 'to-number "~a no es un numero entero valido" s)))))

;; print escribe en la consola y devuelve unit. La consola no es parte del
;; almacén, así que una transacción que aborta no puede deshacerlo.
(define imprimir
  (lambda (v)
    (begin
      (eopl:printf "~a~%" (valor->texto v))
      (valor-unit))))

;; ---- despacho ----

;; aplicar-primitiva : simbolo x lista de valor -> valor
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

;; prim-exp: evalúa los operandos de izquierda a derecha y aplica.
(define eval-prim
  (lambda (op exps amb)
    (aplicar-primitiva op (evaluar-lista exps amb))))

;;; ==========================================================
;;; 9. Interfaz
;;; ==========================================================

(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
      (begin
        (cases programa pgm
          (un-programa (decls cuerpo) (declarar-registros! decls)))
        (chequear-programa pgm)
        (inicializar-almacen!)
        (inicializar-salidas!)
        (cases programa pgm
          (un-programa (decls cuerpo) (value-of cuerpo (ambiente-vacio))))))))

;; Lo que usan las baterías: un texto de TxLang-UV y el valor como texto.
(define correr
  (lambda (texto) (valor->texto (interpretar texto))))

(provide (all-defined-out))