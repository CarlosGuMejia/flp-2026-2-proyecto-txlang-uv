# Informe de AST — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Eduardo Calderon Jaramillo | 2611001 | juan.eduardo.calderon@correounivalle.edu.co |
| Carlos Humberto Gutierrez Mejia | 2059817 | carlos.humberto.gutierrez@correounivalle.edu.co |
| Jesus David Lopez Diaz | 202611029 | jesus.david.lopez@correounivalle.edu.co |

Todos los árboles de este informe son los que produce `scan&parse` sobre el
texto de cada ejemplo: los nodos llevan el nombre del constructor del
datatype y las aristas el nombre del campo. El tipo y el resultado de cada
ejemplo son los que devuelven `tipo-del-programa` y `correr`.

Convenciones de los diagramas: los nodos lilas son constructores de
`expresion`, los morados de `tipo`, los naranjas de `primitiva`, los azules
claros son hojas (identificadores, números, cadenas) y el verde es la raíz
`un-programa`.

---

## 1. Gramática considerada

### 1.1 Especificación léxica

El scanner (`especificacion-lexica`, sección 1 de `interprete-txlang.rkt`)
reconoce estas clases de token. Las palabras reservadas (`let`, `atomic`,
`int`, `to-string`, ...) no van aquí: SLLGEN las toma de los textos literales
de la gramática.

| Token | Expresión regular SLLGEN | Ejemplos | Acción |
|---|---|---|---|
| `espacio` | `(whitespace)` | espacio, tab, salto | se descarta |
| `comentario-linea` | `("//" (arbno (not #\newline)))` | `// hasta el fin` | se descarta |
| `comentario-bloque` | ver el bloque de abajo | ver el bloque de abajo | se descarta |
| `identificador` | `(letter (arbno (or letter digit "-" "_" "?")))` | `x`, `es-par?`, `saldo_1` | `symbol` |
| `numero` | `(digit (arbno digit))` y `("-" digit (arbno digit))` | `42`, `-7` | `number` |
| `flotante` | `(digit (arbno digit) "." digit (arbno digit))` y su versión con `-` | `3.14`, `-0.5` | `number` |
| `cadena` | `("\"" (arbno (not #\")) "\"")` | `"hola"` | `string` (con comillas) |
| `caracter` | `("'" (not #\') "'")` | `'a'` | `string` (con comillas) |

La especificación completa, tal como está en el código:

```racket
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
```

Decisiones:

- **Comentario de bloque.** SLLGEN solo describe repeticiones de "cualquier
  carácter menos uno", así que el comentario de bloque no puede contener `|`.
  No hay forma de decir "hasta la primera aparición de `|#`".
- **Negativos.** El signo es parte del token `numero`, así que `-7` es un
  literal. Ante `-(5, 2)` el scanner no ve un dígito después del `-` y lo lee
  como la primitiva resta. Por la regla del lexema más largo, `-7` siempre
  es un número.
- **Cadenas y caracteres.** SLLGEN entrega el texto *con* sus comillas.
  `value-of` las quita al construir `valor-cadena` y `valor-caracter`.
  Las cadenas no admiten secuencias de escape ni comillas dobles adentro.
- **Identificadores y palabras reservadas.** Ante dos lecturas del mismo
  largo, SLLGEN prefiere la palabra reservada: `to-string` es la primitiva,
  no un identificador. Por eso el tipo de procedimiento se escribe con
  espacios, `(int -> int)`: `int->int` se leería como un solo identificador.

### 1.2 Gramática y constructores

Cada no terminal es un datatype que SLLGEN genera con
`sllgen:make-define-datatypes`. Debajo de cada producción va el
constructor y sus campos.

```bnf
<programa>      ::= {<decl-registro>}* <expresion>
                    un-programa(decls cuerpo)

<decl-registro> ::= record <identificador> "{" {<identificador> : <tipo>}*(,) "}"
                    record-decl(nombre campos tipos)

<tipo>          ::= int                          int-type()
                ::= float                        float-type()
                ::= bool                         bool-type()
                ::= string                       string-type()
                ::= char                         char-type()
                ::= unit                         unit-type()
                ::= ref ( <tipo> )               ref-type(contenido)
                ::= ( {<tipo>}*(,) -> <tipo> )   proc-type(args resultado)
                ::= <identificador>              named-type(nombre)

<expresion>     ::= <numero>                     lit-exp(dato)
                ::= <flotante>                   float-exp(dato)
                ::= <cadena>                     string-exp(dato)
                ::= <caracter>                   char-exp(dato)
                ::= true                         true-exp()
                ::= false                        false-exp()
                ::= unit                         unit-exp()
                ::= <identificador>              var-exp(id)
                ::= let {<identificador> = <expresion>}*(,) in <expresion> end
                    let-exp(ids exps cuerpo)
                ::= ref ( <expresion> )          ref-exp(exp)
                ::= deref ( <expresion> )        deref-exp(exp)
                ::= set <expresion> := <expresion>
                    set-exp(destino valor)
                ::= begin <expresion> {; <expresion>}* end
                    begin-exp(primera resto)
                ::= if <expresion> then <expresion>
                    {elif <expresion> then <expresion>}* else <expresion> end
                    if-exp(prueba rama elif-pruebas elif-ramas sino)
                ::= while <expresion> do <expresion> end
                    while-exp(prueba cuerpo)
                ::= <primitiva> ( {<expresion>}*(,) )
                    prim-exp(prim rands)
                ::= proc ( {<identificador> : <tipo>}*(,) ) <expresion> end
                    proc-exp(params tipos cuerpo)
                ::= apply <expresion> ( {<expresion>}*(,) )
                    apply-exp(rator rands)
                ::= letrec {<tipo> <identificador> ( {<identificador> : <tipo>}*(,) ) = <expresion>}*
                    in <expresion> end
                    letrec-exp(tipos-res nombres params tipos cuerpos cuerpo-letrec)
                ::= atomic <expresion> onfail ( <identificador> ) <expresion> end
                    atomic-exp(cuerpo var manejador)
                ::= abort ( <expresion> )        abort-exp(mensaje)
                ::= new <identificador> "{" {<identificador> = <expresion>}*(,) "}"
                    new-exp(registro campos exps)
                ::= field ( <expresion> , <identificador> )
                    field-exp(exp campo)

<primitiva>     ::= +   sum-prim()        ::= -   minus-prim()      ::= *  mult-prim()
                ::= /   div-prim()        ::= %   mod-prim()
                ::= >   mayor-prim()      ::= <   menor-prim()
                ::= >=  mayorigual-prim() ::= <=  menorigual-prim()
                ::= ==  igual-prim()      ::= !=  diferente-prim()
                ::= and and-prim()        ::= or  or-prim()         ::= not not-prim()
                ::= concat concat-prim()  ::= length length-prim()
                ::= to-string tostring-prim()   ::= to-number tonumber-prim()
                ::= print print-prim()
```

### 1.3 Decisiones gramaticales

- **`{ }+` se escribe como `{ }*`.** SLLGEN no tiene repetición "una o más":
  `separated-list` y `arbno` aceptan cero elementos. Lo que la gramática del
  enunciado pide como `+` se verifica después. Un `let` sin ligaduras parsea,
  igual que una primitiva sin operandos, pero la primitiva la rechaza el
  chequeador por aridad. La excepción es `begin`, que se escribe
  `begin <expresion> {; <expresion>}*` para exigir al menos una expresión
  desde la gramática; por eso `begin-exp` separa `primera` de `resto`.
- **`elif` produce dos listas.** Un `arbno` que contiene dos no terminales
  genera dos campos de lista paralelos: `elif-pruebas` y `elif-ramas`. El
  intérprete y el chequeador las unen con la prueba y la rama del `if`.
- **`letrec` produce cinco listas paralelas** (tipos de retorno, nombres,
  listas de parámetros, listas de tipos y cuerpos) más el cuerpo del
  `letrec`. Entre procedimientos no hay separador, como en el enunciado.
- **`field(e, c)` en lugar de `e.c`.** `<expresion> . <identificador>` es
  recursiva por la izquierda, y un analizador LL(1) como el de SLLGEN no
  puede procesarla.
- **`new R { ... }` en lugar de `R { ... }`.** Sin la palabra `new`, al ver
  un identificador el analizador no sabría si es un `var-exp` o el comienzo
  de una construcción hasta ver el símbolo siguiente. Con `new` la decisión
  se toma con un solo símbolo de anticipación.
- **Las primitivas son un no terminal aparte.** `prim-exp` guarda la
  primitiva como un valor de `primitiva`. `primitiva->simbolo` la convierte
  en el símbolo (`'+`, `'concat`...) que usan el intérprete, el chequeador y
  `unparse`.

### 1.4 `unparse`

`unparse` (sección 3) recorre el árbol con `cases` y reconstruye el texto
con las anotaciones de tipo (`unparse-tipo`). Como la gramática no tiene
operadores infijos, no necesita poner paréntesis según la precedencia: cada
construcción ya trae sus delimitadores. No conserva los comentarios ni los
espacios originales, porque el scanner los descarta. La propiedad que se
prueba en `pruebas-txlang.rkt` con `ida-y-vuelta` es que
`unparse(scan&parse(unparse(scan&parse(t))))` es igual a
`unparse(scan&parse(t))`: el texto que produce vuelve a parsear al mismo
árbol.

---

## 2. Ejemplos de AST

Tres ejemplos pequeños por cada punto del proyecto.

### 2.1 Literales y primitivas

#### Ejemplo 1 — Un entero negativo

**Expresión concreta:**

```text
-7
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["lit-exp"]
  n3["-7"]:::hoja
  n2 -->|dato| n3
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `-7`.

**Explicación:** El signo es parte del token `numero` de la especificación léxica, así que `-7` es una sola hoja y no una resta. Por eso la primitiva resta siempre va con paréntesis: `-(7, 1)`.

---

#### Ejemplo 2 — Primitivas anidadas

**Expresión concreta:**

```text
*(+(1, 2), 3)
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["prim-exp"]
  n3["mult-prim"]:::prim
  n2 -->|prim| n3
  n4["prim-exp"]
  n5["sum-prim"]:::prim
  n4 -->|prim| n5
  n6["lit-exp"]
  n7["1"]:::hoja
  n6 -->|dato| n7
  n4 -->|rand1| n6
  n8["lit-exp"]
  n9["2"]:::hoja
  n8 -->|dato| n9
  n4 -->|rand2| n8
  n2 -->|rand1| n4
  n10["lit-exp"]
  n11["3"]:::hoja
  n10 -->|dato| n11
  n2 -->|rand2| n10
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `9`.

**Explicación:** Cada aplicación de primitiva es un `prim-exp` con dos campos: la primitiva (`mult-prim`, `sum-prim`) y la lista de operandos (`rand1`, `rand2`). Como la gramática no tiene operadores infijos, el árbol no necesita reglas de precedencia: el anidamiento lo dan los paréntesis.

---

#### Ejemplo 3 — Cadenas y conversión

**Expresión concreta:**

```text
concat("a", to-string(3.5))
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["prim-exp"]
  n3["concat-prim"]:::prim
  n2 -->|prim| n3
  n4["string-exp"]
  n5["#quot;a#quot;"]:::hoja
  n4 -->|dato| n5
  n2 -->|rand1| n4
  n6["prim-exp"]
  n7["tostring-prim"]:::prim
  n6 -->|prim| n7
  n8["float-exp"]
  n9["3.5"]:::hoja
  n8 -->|dato| n9
  n6 -->|rand| n8
  n2 -->|rand2| n6
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `string`. **Resultado:** `a3.5`.

**Explicación:** La hoja de `string-exp` guarda el token con sus comillas, tal como lo entrega SLLGEN; `value-of` las quita al construir el valor. `to-string` es una primitiva de un operando, así que su `prim-exp` tiene un solo hijo `rand`.

---

### 2.2 Variables y `let`

#### Ejemplo 4 — Una ligadura

**Expresión concreta:**

```text
let x = 1 in x end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["x"]:::hoja
  n2 -->|id| n3
  n4["lit-exp"]
  n5["1"]:::hoja
  n4 -->|dato| n5
  n2 -->|exp| n4
  n6["var-exp"]
  n7["x"]:::hoja
  n6 -->|id| n7
  n2 -->|cuerpo| n6
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `1`.

**Explicación:** `let-exp` guarda los identificadores, sus expresiones y el cuerpo. La `x` del cuerpo es un `var-exp`: en el árbol no hay nada que la una con la ligadura; esa relación la resuelve el ambiente al evaluar.

---

#### Ejemplo 5 — Dos ligaduras en el mismo `let`

**Expresión concreta:**

```text
let a = 1, b = 2 in +(a, b) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["a"]:::hoja
  n2 -->|id1| n3
  n4["lit-exp"]
  n5["1"]:::hoja
  n4 -->|dato| n5
  n2 -->|exp1| n4
  n6["b"]:::hoja
  n2 -->|id2| n6
  n7["lit-exp"]
  n8["2"]:::hoja
  n7 -->|dato| n8
  n2 -->|exp2| n7
  n9["prim-exp"]
  n10["sum-prim"]:::prim
  n9 -->|prim| n10
  n11["var-exp"]
  n12["a"]:::hoja
  n11 -->|id| n12
  n9 -->|rand1| n11
  n13["var-exp"]
  n14["b"]:::hoja
  n13 -->|id| n14
  n9 -->|rand2| n13
  n2 -->|cuerpo| n9
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `3`.

**Explicación:** Las ligaduras de un mismo `let` son listas paralelas (`id1`/`exp1`, `id2`/`exp2`). Las dos expresiones se evalúan en el ambiente exterior y solo el cuerpo ve a `a` y a `b`.

---

#### Ejemplo 6 — Un `let` que tapa a otro

**Expresión concreta:**

```text
let x = 1 in let x = 10, y = x in +(x, y) end end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["x"]:::hoja
  n2 -->|id| n3
  n4["lit-exp"]
  n5["1"]:::hoja
  n4 -->|dato| n5
  n2 -->|exp| n4
  n6["let-exp"]
  n7["x"]:::hoja
  n6 -->|id1| n7
  n8["lit-exp"]
  n9["10"]:::hoja
  n8 -->|dato| n9
  n6 -->|exp1| n8
  n10["y"]:::hoja
  n6 -->|id2| n10
  n11["var-exp"]
  n12["x"]:::hoja
  n11 -->|id| n12
  n6 -->|exp2| n11
  n13["prim-exp"]
  n14["sum-prim"]:::prim
  n13 -->|prim| n14
  n15["var-exp"]
  n16["x"]:::hoja
  n15 -->|id| n16
  n13 -->|rand1| n15
  n17["var-exp"]
  n18["y"]:::hoja
  n17 -->|id| n18
  n13 -->|rand2| n17
  n6 -->|cuerpo| n13
  n2 -->|cuerpo| n6
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `11`.

**Explicación:** El `let` interno liga `x = 10` e `y = x`, pero la `x` de `y = x` es la exterior (vale 1), porque las ligaduras no se ven entre sí. El cuerpo ve la `x` nueva: el resultado es 11.

---

### 2.3 Almacén: `ref`, `deref` y `set`

#### Ejemplo 7 — Crear y leer una celda

**Expresión concreta:**

```text
deref(ref(5))
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["deref-exp"]
  n3["ref-exp"]
  n4["lit-exp"]
  n5["5"]:::hoja
  n4 -->|dato| n5
  n3 -->|exp| n4
  n2 -->|exp| n3
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `5`.

**Explicación:** `ref-exp` y `deref-exp` tienen un solo hijo. Al evaluar, `ref` reserva una celda en el almacén y devuelve la referencia; `deref` la lee.

---

#### Ejemplo 8 — Escribir en una celda

**Expresión concreta:**

```text
let c = ref(0) in set c := 5 end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["c"]:::hoja
  n2 -->|id| n3
  n4["ref-exp"]
  n5["lit-exp"]
  n6["0"]:::hoja
  n5 -->|dato| n6
  n4 -->|exp| n5
  n2 -->|exp| n4
  n7["set-exp"]
  n8["var-exp"]
  n9["c"]:::hoja
  n8 -->|id| n9
  n7 -->|destino| n8
  n10["lit-exp"]
  n11["5"]:::hoja
  n10 -->|dato| n11
  n7 -->|valor| n10
  n2 -->|cuerpo| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `unit`. **Resultado:** `unit`.

**Explicación:** `set-exp` tiene dos hijos: `destino`, que debe evaluar a una referencia, y `valor`. El identificador `c` nunca se reasigna; lo que cambia es el contenido de la celda. `set` devuelve `unit`.

---

#### Ejemplo 9 — Leer, sumar y escribir

**Expresión concreta:**

```text
let c = ref(0) in begin set c := +(deref(c), 1); deref(c) end end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["c"]:::hoja
  n2 -->|id| n3
  n4["ref-exp"]
  n5["lit-exp"]
  n6["0"]:::hoja
  n5 -->|dato| n6
  n4 -->|exp| n5
  n2 -->|exp| n4
  n7["begin-exp"]
  n8["set-exp"]
  n9["var-exp"]
  n10["c"]:::hoja
  n9 -->|id| n10
  n8 -->|destino| n9
  n11["prim-exp"]
  n12["sum-prim"]:::prim
  n11 -->|prim| n12
  n13["deref-exp"]
  n14["var-exp"]
  n15["c"]:::hoja
  n14 -->|id| n15
  n13 -->|exp| n14
  n11 -->|rand1| n13
  n16["lit-exp"]
  n17["1"]:::hoja
  n16 -->|dato| n17
  n11 -->|rand2| n16
  n8 -->|valor| n11
  n7 -->|primera| n8
  n18["deref-exp"]
  n19["var-exp"]
  n20["c"]:::hoja
  n19 -->|id| n20
  n18 -->|exp| n19
  n7 -->|resto| n18
  n2 -->|cuerpo| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `1`.

**Explicación:** El `begin-exp` separa la primera expresión (`primera`) del resto (`resto`), porque la gramática exige al menos una. El destino de `set` es una expresión cualquiera, no solo un identificador.

---

### 2.4 Secuencia, condicionales y ciclo

#### Ejemplo 10 — Secuencia con efecto

**Expresión concreta:**

```text
begin print("a"); 1 end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["begin-exp"]
  n3["prim-exp"]
  n4["print-prim"]:::prim
  n3 -->|prim| n4
  n5["string-exp"]
  n6["#quot;a#quot;"]:::hoja
  n5 -->|dato| n6
  n3 -->|rand| n5
  n2 -->|primera| n3
  n7["lit-exp"]
  n8["1"]:::hoja
  n7 -->|dato| n8
  n2 -->|resto| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `1` (imprime `a`).

**Explicación:** `begin` evalúa de izquierda a derecha y devuelve la última expresión. `print` imprime `a` y devuelve `unit`, que se descarta.

---

#### Ejemplo 11 — `if` con `elif`

**Expresión concreta:**

```text
let x = 0 in if <(x, 0) then -1 elif ==(x, 0) then 0 else 1 end end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["x"]:::hoja
  n2 -->|id| n3
  n4["lit-exp"]
  n5["0"]:::hoja
  n4 -->|dato| n5
  n2 -->|exp| n4
  n6["if-exp"]
  n7["prim-exp"]
  n8["menor-prim"]:::prim
  n7 -->|prim| n8
  n9["var-exp"]
  n10["x"]:::hoja
  n9 -->|id| n10
  n7 -->|rand1| n9
  n11["lit-exp"]
  n12["0"]:::hoja
  n11 -->|dato| n12
  n7 -->|rand2| n11
  n6 -->|prueba| n7
  n13["lit-exp"]
  n14["-1"]:::hoja
  n13 -->|dato| n14
  n6 -->|rama| n13
  n15["prim-exp"]
  n16["igual-prim"]:::prim
  n15 -->|prim| n16
  n17["var-exp"]
  n18["x"]:::hoja
  n17 -->|id| n18
  n15 -->|rand1| n17
  n19["lit-exp"]
  n20["0"]:::hoja
  n19 -->|dato| n20
  n15 -->|rand2| n19
  n6 -->|elif-prueba| n15
  n21["lit-exp"]
  n22["0"]:::hoja
  n21 -->|dato| n22
  n6 -->|elif-rama| n21
  n23["lit-exp"]
  n24["1"]:::hoja
  n23 -->|dato| n24
  n6 -->|sino| n23
  n2 -->|cuerpo| n6
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `0`.

**Explicación:** Las ramas `elif` se guardan como dos listas paralelas (`elif-prueba`, `elif-rama`) porque en SLLGEN un `arbno` con dos no terminales produce dos campos de lista. El intérprete las une con la prueba y la rama del `if` y las recorre en orden; la rama `sino` es obligatoria.

---

#### Ejemplo 12 — Ciclo `while`

**Expresión concreta:**

```text
let c = ref(0) in while <(deref(c), 3) do set c := +(deref(c), 1) end end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["c"]:::hoja
  n2 -->|id| n3
  n4["ref-exp"]
  n5["lit-exp"]
  n6["0"]:::hoja
  n5 -->|dato| n6
  n4 -->|exp| n5
  n2 -->|exp| n4
  n7["while-exp"]
  n8["prim-exp"]
  n9["menor-prim"]:::prim
  n8 -->|prim| n9
  n10["deref-exp"]
  n11["var-exp"]
  n12["c"]:::hoja
  n11 -->|id| n12
  n10 -->|exp| n11
  n8 -->|rand1| n10
  n13["lit-exp"]
  n14["3"]:::hoja
  n13 -->|dato| n14
  n8 -->|rand2| n13
  n7 -->|prueba| n8
  n15["set-exp"]
  n16["var-exp"]
  n17["c"]:::hoja
  n16 -->|id| n17
  n15 -->|destino| n16
  n18["prim-exp"]
  n19["sum-prim"]:::prim
  n18 -->|prim| n19
  n20["deref-exp"]
  n21["var-exp"]
  n22["c"]:::hoja
  n21 -->|id| n22
  n20 -->|exp| n21
  n18 -->|rand1| n20
  n23["lit-exp"]
  n24["1"]:::hoja
  n23 -->|dato| n24
  n18 -->|rand2| n23
  n15 -->|valor| n18
  n7 -->|cuerpo| n15
  n2 -->|cuerpo| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `unit`. **Resultado:** `unit`.

**Explicación:** `while-exp` guarda la prueba y el cuerpo. Sin el almacén el ciclo no podría terminar nunca con prueba verdadera, porque ninguna variable cambia: lo que cambia es la celda de `c`.

---

### 2.5 Procedimientos y aplicación

#### Ejemplo 13 — Un procedimiento

**Expresión concreta:**

```text
proc (x: int) +(x, 1) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["proc-exp"]
  n3["x"]:::hoja
  n2 -->|param| n3
  n4["int-type"]:::tipo
  n2 -->|tipo| n4
  n5["prim-exp"]
  n6["sum-prim"]:::prim
  n5 -->|prim| n6
  n7["var-exp"]
  n8["x"]:::hoja
  n7 -->|id| n8
  n5 -->|rand1| n7
  n9["lit-exp"]
  n10["1"]:::hoja
  n9 -->|dato| n10
  n5 -->|rand2| n9
  n2 -->|cuerpo| n5
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `(int -> int)`. **Resultado:** `<procedimiento>`.

**Explicación:** `proc-exp` guarda los parámetros, el tipo declarado de cada uno (un subárbol de `tipo`) y el cuerpo. Su tipo es `(int -> int)`.

---

#### Ejemplo 14 — Aplicación con dos argumentos

**Expresión concreta:**

```text
apply proc (x: int, y: int) -(x, y) end (5, 3)
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["apply-exp"]
  n3["proc-exp"]
  n4["x"]:::hoja
  n3 -->|param1| n4
  n5["int-type"]:::tipo
  n3 -->|tipo1| n5
  n6["y"]:::hoja
  n3 -->|param2| n6
  n7["int-type"]:::tipo
  n3 -->|tipo2| n7
  n8["prim-exp"]
  n9["minus-prim"]:::prim
  n8 -->|prim| n9
  n10["var-exp"]
  n11["x"]:::hoja
  n10 -->|id| n11
  n8 -->|rand1| n10
  n12["var-exp"]
  n13["y"]:::hoja
  n12 -->|id| n13
  n8 -->|rand2| n12
  n3 -->|cuerpo| n8
  n2 -->|rator| n3
  n14["lit-exp"]
  n15["5"]:::hoja
  n14 -->|dato| n15
  n2 -->|rand1| n14
  n16["lit-exp"]
  n17["3"]:::hoja
  n16 -->|dato| n17
  n2 -->|rand2| n16
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `2`.

**Explicación:** `apply-exp` tiene el operador (`rator`) y la lista de operandos (`rand1`, `rand2`). El operador puede ser cualquier expresión que evalúe a un procedimiento; aquí es un `proc-exp` literal.

---

#### Ejemplo 15 — Paso de una referencia

**Expresión concreta:**

```text
let doble = proc (r: ref(int)) set r := *(deref(r), 2) end in apply doble(ref(4)) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["let-exp"]
  n3["doble"]:::hoja
  n2 -->|id| n3
  n4["proc-exp"]
  n5["r"]:::hoja
  n4 -->|param| n5
  n6["ref-type"]:::tipo
  n7["int-type"]:::tipo
  n6 -->|contenido| n7
  n4 -->|tipo| n6
  n8["set-exp"]
  n9["var-exp"]
  n10["r"]:::hoja
  n9 -->|id| n10
  n8 -->|destino| n9
  n11["prim-exp"]
  n12["mult-prim"]:::prim
  n11 -->|prim| n12
  n13["deref-exp"]
  n14["var-exp"]
  n15["r"]:::hoja
  n14 -->|id| n15
  n13 -->|exp| n14
  n11 -->|rand1| n13
  n16["lit-exp"]
  n17["2"]:::hoja
  n16 -->|dato| n17
  n11 -->|rand2| n16
  n8 -->|valor| n11
  n4 -->|cuerpo| n8
  n2 -->|exp| n4
  n18["apply-exp"]
  n19["var-exp"]
  n20["doble"]:::hoja
  n19 -->|id| n20
  n18 -->|rator| n19
  n21["ref-exp"]
  n22["lit-exp"]
  n23["4"]:::hoja
  n22 -->|dato| n23
  n21 -->|exp| n22
  n18 -->|rand| n21
  n2 -->|cuerpo| n18
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `unit`. **Resultado:** `unit`.

**Explicación:** El parámetro es de tipo `ref(int)`: el procedimiento recibe la referencia, no una copia del contenido, así que su escritura se ve afuera. Es el paso por referencia sin una forma sintáctica aparte.

---

### 2.6 Recursión con `letrec`

#### Ejemplo 16 — Un procedimiento sin parámetros

**Expresión concreta:**

```text
letrec int cero () = 0 in apply cero() end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["letrec-exp"]
  n3["int-type"]:::tipo
  n2 -->|tipo-res| n3
  n4["cero"]:::hoja
  n2 -->|nombre| n4
  n5["params cero"]:::aux
  n2 -->|params| n5
  n6["lit-exp"]
  n7["0"]:::hoja
  n6 -->|dato| n7
  n2 -->|cuerpo| n6
  n8["apply-exp"]
  n9["var-exp"]
  n10["cero"]:::hoja
  n9 -->|id| n10
  n8 -->|rator| n9
  n2 -->|cuerpo-letrec| n8
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `0`.

**Explicación:** Cada procedimiento de `letrec` aporta cuatro campos: el tipo de retorno, el nombre, los parámetros con sus tipos y el cuerpo. En el diagrama los parámetros se agrupan en un nodo auxiliar `params` (aquí vacío) para que se vea a qué procedimiento pertenecen.

---

#### Ejemplo 17 — Recursión simple

**Expresión concreta:**

```text
letrec int suma (n: int) = if ==(n, 0) then 0 else +(n, apply suma(-(n, 1))) end in apply suma(3) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["letrec-exp"]
  n3["int-type"]:::tipo
  n2 -->|tipo-res| n3
  n4["suma"]:::hoja
  n2 -->|nombre| n4
  n5["params suma"]:::aux
  n6["n"]:::hoja
  n5 -->|param| n6
  n7["int-type"]:::tipo
  n5 -->|tipo| n7
  n2 -->|params| n5
  n8["if-exp"]
  n9["prim-exp"]
  n10["igual-prim"]:::prim
  n9 -->|prim| n10
  n11["var-exp"]
  n12["n"]:::hoja
  n11 -->|id| n12
  n9 -->|rand1| n11
  n13["lit-exp"]
  n14["0"]:::hoja
  n13 -->|dato| n14
  n9 -->|rand2| n13
  n8 -->|prueba| n9
  n15["lit-exp"]
  n16["0"]:::hoja
  n15 -->|dato| n16
  n8 -->|rama| n15
  n17["prim-exp"]
  n18["sum-prim"]:::prim
  n17 -->|prim| n18
  n19["var-exp"]
  n20["n"]:::hoja
  n19 -->|id| n20
  n17 -->|rand1| n19
  n21["apply-exp"]
  n22["var-exp"]
  n23["suma"]:::hoja
  n22 -->|id| n23
  n21 -->|rator| n22
  n24["prim-exp"]
  n25["minus-prim"]:::prim
  n24 -->|prim| n25
  n26["var-exp"]
  n27["n"]:::hoja
  n26 -->|id| n27
  n24 -->|rand1| n26
  n28["lit-exp"]
  n29["1"]:::hoja
  n28 -->|dato| n29
  n24 -->|rand2| n28
  n21 -->|rand| n24
  n17 -->|rand2| n21
  n8 -->|sino| n17
  n2 -->|cuerpo| n8
  n30["apply-exp"]
  n31["var-exp"]
  n32["suma"]:::hoja
  n31 -->|id| n32
  n30 -->|rator| n31
  n33["lit-exp"]
  n34["3"]:::hoja
  n33 -->|dato| n34
  n30 -->|rand| n33
  n2 -->|cuerpo-letrec| n30
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `6`.

**Explicación:** Dentro del cuerpo, `suma` es un `var-exp` como cualquier otro. Lo que permite la llamada recursiva no está en el árbol, sino en el ambiente recursivo que arma `eval-letrec` y en el tipo declarado que el chequeador agrega antes de revisar el cuerpo.

---

#### Ejemplo 18 — Recursión mutua

**Expresión concreta:**

```text
letrec bool par (n: int) = if ==(n, 0) then true else apply impar(-(n, 1)) end bool impar (n: int) = if ==(n, 0) then false else apply par(-(n, 1)) end in apply par(2) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["letrec-exp"]
  n3["bool-type"]:::tipo
  n2 -->|tipo-res1| n3
  n4["par"]:::hoja
  n2 -->|nombre1| n4
  n5["params par"]:::aux
  n6["n"]:::hoja
  n5 -->|param| n6
  n7["int-type"]:::tipo
  n5 -->|tipo| n7
  n2 -->|params1| n5
  n8["if-exp"]
  n9["prim-exp"]
  n10["igual-prim"]:::prim
  n9 -->|prim| n10
  n11["var-exp"]
  n12["n"]:::hoja
  n11 -->|id| n12
  n9 -->|rand1| n11
  n13["lit-exp"]
  n14["0"]:::hoja
  n13 -->|dato| n14
  n9 -->|rand2| n13
  n8 -->|prueba| n9
  n15["true-exp"]
  n8 -->|rama| n15
  n16["apply-exp"]
  n17["var-exp"]
  n18["impar"]:::hoja
  n17 -->|id| n18
  n16 -->|rator| n17
  n19["prim-exp"]
  n20["minus-prim"]:::prim
  n19 -->|prim| n20
  n21["var-exp"]
  n22["n"]:::hoja
  n21 -->|id| n22
  n19 -->|rand1| n21
  n23["lit-exp"]
  n24["1"]:::hoja
  n23 -->|dato| n24
  n19 -->|rand2| n23
  n16 -->|rand| n19
  n8 -->|sino| n16
  n2 -->|cuerpo1| n8
  n25["bool-type"]:::tipo
  n2 -->|tipo-res2| n25
  n26["impar"]:::hoja
  n2 -->|nombre2| n26
  n27["params impar"]:::aux
  n28["n"]:::hoja
  n27 -->|param| n28
  n29["int-type"]:::tipo
  n27 -->|tipo| n29
  n2 -->|params2| n27
  n30["if-exp"]
  n31["prim-exp"]
  n32["igual-prim"]:::prim
  n31 -->|prim| n32
  n33["var-exp"]
  n34["n"]:::hoja
  n33 -->|id| n34
  n31 -->|rand1| n33
  n35["lit-exp"]
  n36["0"]:::hoja
  n35 -->|dato| n36
  n31 -->|rand2| n35
  n30 -->|prueba| n31
  n37["false-exp"]
  n30 -->|rama| n37
  n38["apply-exp"]
  n39["var-exp"]
  n40["par"]:::hoja
  n39 -->|id| n40
  n38 -->|rator| n39
  n41["prim-exp"]
  n42["minus-prim"]:::prim
  n41 -->|prim| n42
  n43["var-exp"]
  n44["n"]:::hoja
  n43 -->|id| n44
  n41 -->|rand1| n43
  n45["lit-exp"]
  n46["1"]:::hoja
  n45 -->|dato| n46
  n41 -->|rand2| n45
  n38 -->|rand| n41
  n30 -->|sino| n38
  n2 -->|cuerpo2| n30
  n47["apply-exp"]
  n48["var-exp"]
  n49["par"]:::hoja
  n48 -->|id| n49
  n47 -->|rator| n48
  n50["lit-exp"]
  n51["2"]:::hoja
  n50 -->|dato| n51
  n47 -->|rand| n50
  n2 -->|cuerpo-letrec| n47
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `bool`. **Resultado:** `true`.

**Explicación:** Un solo `letrec-exp` con dos procedimientos: los campos llevan índice (`nombre1`, `cuerpo1`, `nombre2`, `cuerpo2`). Cada cuerpo nombra al otro, y los dos nombres están ligados en el mismo ambiente recursivo.

---

### 2.7 Transacciones: `atomic` y `abort`

#### Ejemplo 19 — Un bloque que confirma

**Expresión concreta:**

```text
atomic 1 onfail (m) 0 end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["atomic-exp"]
  n3["lit-exp"]
  n4["1"]:::hoja
  n3 -->|dato| n4
  n2 -->|cuerpo| n3
  n5["m"]:::hoja
  n2 -->|var| n5
  n6["lit-exp"]
  n7["0"]:::hoja
  n6 -->|dato| n7
  n2 -->|manejador| n6
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `1`.

**Explicación:** `atomic-exp` tiene tres campos: el cuerpo, el identificador del manejador (`var`) y el manejador. El cuerpo termina sin abortar, así que el bloque vale 1 y el manejador no se evalúa.

---

#### Ejemplo 20 — Un bloque que aborta

**Expresión concreta:**

```text
atomic abort("x") onfail (m) length(m) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["atomic-exp"]
  n3["abort-exp"]
  n4["string-exp"]
  n5["#quot;x#quot;"]:::hoja
  n4 -->|dato| n5
  n3 -->|mensaje| n4
  n2 -->|cuerpo| n3
  n6["m"]:::hoja
  n2 -->|var| n6
  n7["prim-exp"]
  n8["length-prim"]:::prim
  n7 -->|prim| n8
  n9["var-exp"]
  n10["m"]:::hoja
  n9 -->|id| n10
  n7 -->|rand| n9
  n2 -->|manejador| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `1`.

**Explicación:** `abort-exp` tiene un solo hijo: la expresión del mensaje. Al abortar, el manejador se evalúa con `m` ligado a `"x"` y el bloque vale `length(m)`, es decir 1. El tipo del cuerpo es `sin-retorno`, que se une con el `int` del manejador.

---

#### Ejemplo 21 — Bloques anidados

**Expresión concreta:**

```text
atomic atomic abort("h") onfail (m) abort(m) end onfail (m) concat("padre: ", m) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["atomic-exp"]
  n3["atomic-exp"]
  n4["abort-exp"]
  n5["string-exp"]
  n6["#quot;h#quot;"]:::hoja
  n5 -->|dato| n6
  n4 -->|mensaje| n5
  n3 -->|cuerpo| n4
  n7["m"]:::hoja
  n3 -->|var| n7
  n8["abort-exp"]
  n9["var-exp"]
  n10["m"]:::hoja
  n9 -->|id| n10
  n8 -->|mensaje| n9
  n3 -->|manejador| n8
  n2 -->|cuerpo| n3
  n11["m"]:::hoja
  n2 -->|var| n11
  n12["prim-exp"]
  n13["concat-prim"]:::prim
  n12 -->|prim| n13
  n14["string-exp"]
  n15["#quot;padre: #quot;"]:::hoja
  n14 -->|dato| n15
  n12 -->|rand1| n14
  n16["var-exp"]
  n17["m"]:::hoja
  n16 -->|id| n17
  n12 -->|rand2| n16
  n2 -->|manejador| n12
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `string`. **Resultado:** `padre: h`.

**Explicación:** El cuerpo del `atomic-exp` externo es otro `atomic-exp`. La hija aborta; su manejador vuelve a abortar, y como el manejador corre fuera de la transacción hija, ese segundo aborto lo atrapa el padre. Resultado: `padre: h`.

---

### 2.8 Registros: `record`, `new` y `field`

#### Ejemplo 22 — Declarar y construir

**Expresión concreta:**

```text
record Punto { x: int, y: int } new Punto { x = 1, y = 2 }
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["record-decl"]
  n3["Punto"]:::hoja
  n2 -->|nombre| n3
  n4["x"]:::hoja
  n2 -->|param1| n4
  n5["int-type"]:::tipo
  n2 -->|tipo1| n5
  n6["y"]:::hoja
  n2 -->|param2| n6
  n7["int-type"]:::tipo
  n2 -->|tipo2| n7
  n1 -->|decl| n2
  n8["new-exp"]
  n9["Punto"]:::hoja
  n8 -->|registro| n9
  n10["x"]:::hoja
  n8 -->|campo1| n10
  n11["lit-exp"]
  n12["1"]:::hoja
  n11 -->|dato| n12
  n8 -->|exp1| n11
  n13["y"]:::hoja
  n8 -->|campo2| n13
  n14["lit-exp"]
  n15["2"]:::hoja
  n14 -->|dato| n15
  n8 -->|exp2| n14
  n1 -->|cuerpo| n8
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `Punto`. **Resultado:** `Punto { x = 1, y = 2 }`.

**Explicación:** La declaración `record-decl` cuelga de `un-programa` (campo `decl`), antes del cuerpo. `new-exp` guarda el nombre del registro y dos listas paralelas: los campos y sus expresiones, en el orden en que se escribieron.

---

#### Ejemplo 23 — Campos en otro orden y acceso

**Expresión concreta:**

```text
record Punto { x: int, y: int } field(new Punto { y = 2, x = 1 }, y)
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["record-decl"]
  n3["Punto"]:::hoja
  n2 -->|nombre| n3
  n4["x"]:::hoja
  n2 -->|param1| n4
  n5["int-type"]:::tipo
  n2 -->|tipo1| n5
  n6["y"]:::hoja
  n2 -->|param2| n6
  n7["int-type"]:::tipo
  n2 -->|tipo2| n7
  n1 -->|decl| n2
  n8["field-exp"]
  n9["new-exp"]
  n10["Punto"]:::hoja
  n9 -->|registro| n10
  n11["y"]:::hoja
  n9 -->|campo1| n11
  n12["lit-exp"]
  n13["2"]:::hoja
  n12 -->|dato| n13
  n9 -->|exp1| n12
  n14["x"]:::hoja
  n9 -->|campo2| n14
  n15["lit-exp"]
  n16["1"]:::hoja
  n15 -->|dato| n16
  n9 -->|exp2| n15
  n8 -->|exp| n9
  n17["y"]:::hoja
  n8 -->|campo| n17
  n1 -->|cuerpo| n8
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `2`.

**Explicación:** En el árbol los campos quedan en el orden escrito (`y` antes que `x`); `eval-new` los reordena según la declaración. `field-exp` guarda la expresión y el nombre del campo como hoja: por eso el acceso se escribe `field(e, campo)` y no con punto, que haría la gramática recursiva por la izquierda.

---

#### Ejemplo 24 — Un campo mutable

**Expresión concreta:**

```text
record Cuenta { titular: string, saldo: ref(int) } let c = new Cuenta { titular = "Ana", saldo = ref(5) } in deref(field(c, saldo)) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["record-decl"]
  n3["Cuenta"]:::hoja
  n2 -->|nombre| n3
  n4["titular"]:::hoja
  n2 -->|param1| n4
  n5["string-type"]:::tipo
  n2 -->|tipo1| n5
  n6["saldo"]:::hoja
  n2 -->|param2| n6
  n7["ref-type"]:::tipo
  n8["int-type"]:::tipo
  n7 -->|contenido| n8
  n2 -->|tipo2| n7
  n1 -->|decl| n2
  n9["let-exp"]
  n10["c"]:::hoja
  n9 -->|id| n10
  n11["new-exp"]
  n12["Cuenta"]:::hoja
  n11 -->|registro| n12
  n13["titular"]:::hoja
  n11 -->|campo1| n13
  n14["string-exp"]
  n15["#quot;Ana#quot;"]:::hoja
  n14 -->|dato| n15
  n11 -->|exp1| n14
  n16["saldo"]:::hoja
  n11 -->|campo2| n16
  n17["ref-exp"]
  n18["lit-exp"]
  n19["5"]:::hoja
  n18 -->|dato| n19
  n17 -->|exp| n18
  n11 -->|exp2| n17
  n9 -->|exp| n11
  n20["deref-exp"]
  n21["field-exp"]
  n22["var-exp"]
  n23["c"]:::hoja
  n22 -->|id| n23
  n21 -->|exp| n22
  n24["saldo"]:::hoja
  n21 -->|campo| n24
  n20 -->|exp| n21
  n9 -->|cuerpo| n20
  n1 -->|cuerpo| n9
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `int`. **Resultado:** `5`.

**Explicación:** El campo `saldo` es de tipo `ref(int)` (subárbol `ref-type`). El registro es inmutable; lo mutable es la celda que guarda en ese campo.

---

### 2.9 Tipos

#### Ejemplo 25 — Un tipo de procedimiento como parámetro

**Expresión concreta:**

```text
proc (f: (int, int -> bool)) apply f(1, 2) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["proc-exp"]
  n3["f"]:::hoja
  n2 -->|param| n3
  n4["proc-type"]:::tipo
  n5["int-type"]:::tipo
  n4 -->|arg1| n5
  n6["int-type"]:::tipo
  n4 -->|arg2| n6
  n7["bool-type"]:::tipo
  n4 -->|resultado| n7
  n2 -->|tipo| n4
  n8["apply-exp"]
  n9["var-exp"]
  n10["f"]:::hoja
  n9 -->|id| n10
  n8 -->|rator| n9
  n11["lit-exp"]
  n12["1"]:::hoja
  n11 -->|dato| n12
  n8 -->|rand1| n11
  n13["lit-exp"]
  n14["2"]:::hoja
  n13 -->|dato| n14
  n8 -->|rand2| n13
  n2 -->|cuerpo| n8
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `((int, int -> bool) -> bool)`. **Resultado:** `<procedimiento>`.

**Explicación:** Un `proc-type` tiene la lista de tipos de los argumentos (`arg1`, `arg2`) y el tipo del resultado. El tipo del programa es `((int, int -> bool) -> bool)`.

---

#### Ejemplo 26 — Referencias anidadas

**Expresión concreta:**

```text
proc (r: ref(ref(int))) deref(deref(r)) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["proc-exp"]
  n3["r"]:::hoja
  n2 -->|param| n3
  n4["ref-type"]:::tipo
  n5["ref-type"]:::tipo
  n6["int-type"]:::tipo
  n5 -->|contenido| n6
  n4 -->|contenido| n5
  n2 -->|tipo| n4
  n7["deref-exp"]
  n8["deref-exp"]
  n9["var-exp"]
  n10["r"]:::hoja
  n9 -->|id| n10
  n8 -->|exp| n9
  n7 -->|exp| n8
  n2 -->|cuerpo| n7
  n1 -->|cuerpo| n2
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `(ref(ref(int)) -> int)`. **Resultado:** `<procedimiento>`.

**Explicación:** `ref-type` es recursivo: `ref(ref(int))` es un `ref-type` cuyo contenido es otro `ref-type`. Cada `deref` quita un nivel, así que el cuerpo es de tipo `int`.

---

#### Ejemplo 27 — Un registro como tipo

**Expresión concreta:**

```text
record P { x: int } proc (p: P, g: (-> unit)) apply g() end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]:::raiz
  n2["record-decl"]
  n3["P"]:::hoja
  n2 -->|nombre| n3
  n4["x"]:::hoja
  n2 -->|param| n4
  n5["int-type"]:::tipo
  n2 -->|tipo| n5
  n1 -->|decl| n2
  n6["proc-exp"]
  n7["p"]:::hoja
  n6 -->|param1| n7
  n8["named-type"]:::tipo
  n9["P"]:::hoja
  n8 -->|nombre| n9
  n6 -->|tipo1| n8
  n10["g"]:::hoja
  n6 -->|param2| n10
  n11["proc-type"]:::tipo
  n12["unit-type"]:::tipo
  n11 -->|resultado| n12
  n6 -->|tipo2| n11
  n13["apply-exp"]
  n14["var-exp"]
  n15["g"]:::hoja
  n14 -->|id| n15
  n13 -->|rator| n14
  n6 -->|cuerpo| n13
  n1 -->|cuerpo| n6
  classDef hoja fill:#eef6ff,stroke:#5b8bd6,color:#1d3d6b;
  classDef tipo fill:#f3ecff,stroke:#8a63d2,color:#3b2470;
  classDef prim fill:#fff4e0,stroke:#c98a1b,color:#5c3d00;
  classDef raiz fill:#e8f5e9,stroke:#43a047,color:#1b5e20;
  classDef aux fill:#f5f5f5,stroke:#9e9e9e,color:#424242;
```

**Tipo:** `(P, (-> unit) -> unit)`. **Resultado:** `<procedimiento>`.

**Explicación:** Un nombre de registro usado como tipo es un `named-type`. `(-> unit)` es un `proc-type` sin argumentos. El chequeador verifica que `P` esté declarado.

---

## 3. Traza de evaluación

**Expresión a evaluar:** muestra el alcance léxico. La clausura de `f` ve la
`x` de donde se creó (5), no la del lugar donde se aplica (100).

```text
let x = 5 in
  let f = proc (y: int) +(x, y) end in
    let x = 100 in apply f(1) end
  end
end
```

**Ambiente inicial:** $\rho_0 = [\,]$ (`ambiente-vacio`).

**Pasos de la traza:**

1. $\text{value-of}(\texttt{let x = 5 in} \ldots, \rho_0)$: evalúa `5` en
   $\rho_0$ y extiende: $\rho_1 = [x = 5]\rho_0$.
2. $\text{value-of}(\texttt{let f = proc} \ldots, \rho_1)$: `eval-proc` crea la
   clausura $c = \langle (y),\ \texttt{+(x, y)},\ \rho_1 \rangle$, que guarda
   $\rho_1$. Extiende: $\rho_2 = [f = c]\rho_1$.
3. $\text{value-of}(\texttt{let x = 100 in} \ldots, \rho_2)$: $\rho_3 = [x = 100]\rho_2$.
4. $\text{value-of}(\texttt{apply f(1)}, \rho_3)$: el operador vale $c$ y el
   argumento vale 1. `aplicar-clausura` evalúa el cuerpo en el ambiente de
   **creación** extendido: $\rho_4 = [y = 1]\rho_1$. No usa $\rho_3$.
5. $\text{value-of}(\texttt{+(x, y)}, \rho_4)$: `apply-env` encuentra
   $y = 1$ en $\rho_4$ y $x = 5$ en $\rho_1$.
6. $\quad \rightarrow 5 + 1 = 6$.

**Diagrama de la cadena de ambientes:**

```mermaid
graph LR
  E3["ρ3: x = 100"] -->|extiende| E2["ρ2: f = clausura c"]
  E2 -->|extiende| E1["ρ1: x = 5"]
  E1 -->|extiende| V[ambiente-vacio]
  E4["ρ4: y = 1"] -->|extiende| E1
  C(["clausura c: (y), +(x, y)"]) -.->|guarda| E1
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

$\rho_4$ cuelga de $\rho_1$ y no de $\rho_3$: esa es la diferencia entre
alcance léxico (este intérprete, resultado 6) y alcance dinámico (que daría
101).

### 3.1 Traza de un ambiente recursivo

```text
letrec int suma (n: int) = if ==(n, 0) then 0 else +(n, apply suma(-(n, 1))) end
in apply suma(2) end
```

1. `eval-letrec` crea $\rho_r = \text{ambiente-recursivo}([suma], [(n)], [cuerpo], \rho_0)$.
   No construye la clausura todavía.
2. `apply suma(2)` en $\rho_r$: `apply-env` encuentra `suma` en $\rho_r$ y
   **arma en ese momento** la clausura $\langle (n), cuerpo, \rho_r \rangle$,
   cuyo ambiente es el mismo $\rho_r$.
3. El cuerpo corre en $[n = 2]\rho_r$. Allí `suma` vuelve a encontrarse en
   $\rho_r$, y así sigue con $n = 1$ y $n = 0$.
4. Resultado: $2 + 1 + 0 = 3$.

```mermaid
graph LR
  A2["[n = 2]"] -->|extiende| R["ρr: ambiente-recursivo suma"]
  A1["[n = 1]"] -->|extiende| R
  A0["[n = 0]"] -->|extiende| R
  R -->|extiende| V[ambiente-vacio]
  R -. "apply-env suma arma ⟨(n), cuerpo, ρr⟩" .-> R
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

---

## 4. Estado del almacén en una transacción

En los diagramas, cada celda va con su posición y su contenido. El registro
de la transacción guarda el tamaño del almacén al abrirla y, para cada celda
que ya existía, el valor que tenía antes de su **primera** escritura en la
transacción. La escritura más reciente va primero.

### 4.1 Un bloque que aborta: escrituras repetidas y una celda creada adentro

**Programa** (resultado: `30`):

```text
let a = ref(10), b = ref(20) in
  begin
    atomic
      begin
        set a := 11;
        set a := 12;
        ref(99);
        set b := 21;
        abort("no")
      end
    onfail (m) unit
    end;
    +(deref(a), deref(b))
  end
end
```

**Antes de entrar al bloque:**

```mermaid
graph LR
  subgraph almacen_0 [Almacén al entrar]
    c0["0: 10 (a)"]
    c1["1: 20 (b)"]
  end
```

**Dentro del bloque, con las escrituras hechas, justo antes de `abort`:**

```mermaid
graph LR
  subgraph almacen_1 [Almacén dentro del bloque]
    d0["0: 12"]
    d1["1: 21"]
    d2["2: 99 (creada adentro)"]
  end
  subgraph diario [Registro de la transacción, tamaño al abrir = 2]
    r1["1 → 20"]
    r0["0 → 10"]
  end
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class d0,d1,d2 nuevo;
```

**Después de revertir:**

```mermaid
graph LR
  subgraph almacen_2 [Almacén tras revertir]
    e0["0: 10"]
    e1["1: 20"]
  end
```

**Explicación:**

- `set a := 11` es la primera escritura de la celda 0 en la transacción.
  Se anota `0 → 10`, el valor anterior. `set a := 12` no anota nada, porque
  el valor de entrada ya está guardado.
- `ref(99)` crea la celda 2. Como $2 \geq 2$ (el tamaño al abrir), no se
  anota.
- `set b := 21` anota `1 → 20`.
- Mientras tanto, `deref` lee el almacén real, así que dentro del bloque
  vería 12 y 21: las lecturas ven lo tentativo.
- `abort("no")` salta a la salida del bloque. `almacen-revertir-transaccion!`
  restaura en orden inverso: primero `1 → 20`, luego `0 → 10`. Después corta
  el almacén a 2 celdas, y la celda 2 desaparece. El almacén queda idéntico
  al de antes: $10 + 20 = 30$.

### 4.2 Transacciones anidadas: traza del ejemplo 4 del anexo

```text
let a = ref(1), b = ref(1) in
  begin
    atomic
      begin
        set a := 2;
        atomic
          begin set b := 99; abort("la hija falla") end
        onfail (m) print(m)
        end;
        set b := +(deref(b), 10)
      end
    onfail (m) print("aqui no deberia entrar")
    end;
    print(deref(a));
    print(deref(b))
  end
end
```

Celdas: `a` = 0, `b` = 1. La pila de transacciones se escribe con la más
interna a la izquierda. Cada entrada es `T(tamaño, registro)`. La pila de
salidas (`pila-salidas`) tiene siempre una continuación por cada transacción
abierta.

| Paso | Qué se evalúa | Almacén | Pila de transacciones | Consola |
|---|---|---|---|---|
| 0 | `ref(1)`, `ref(1)` | `[1, 1]` | — | |
| 1 | entra al `atomic` padre | `[1, 1]` | `T(2, [])` | |
| 2 | `set a := 2` (primera escritura de 0) | `[2, 1]` | `T(2, [0→1])` | |
| 3 | entra al `atomic` hija | `[2, 1]` | `T(2, [])`, `T(2, [0→1])` | |
| 4 | `set b := 99` (primera escritura de 1 en la hija) | `[2, 99]` | `T(2, [1→1])`, `T(2, [0→1])` | |
| 5 | `abort("la hija falla")`: salta a la salida de la hija y revierte **solo** su registro | `[2, 1]` | `T(2, [0→1])` | |
| 6 | manejador de la hija, ya fuera de ella | `[2, 1]` | `T(2, [0→1])` | `la hija falla` |
| 7 | `set b := +(deref(b), 10)` lee 1, escribe 11 y la padre anota `1→1` | `[2, 11]` | `T(2, [1→1, 0→1])` | |
| 8 | el cuerpo del padre termina: confirma; sin abuela, el registro se descarta | `[2, 11]` | — | |
| 9 | `print(deref(a))`, `print(deref(b))` | `[2, 11]` | — | `2`, `11` |

Estado en el paso 4, con las dos transacciones abiertas:

```mermaid
graph LR
  subgraph almacen [Almacén en el paso 4]
    a0["0: 2 (a)"]
    a1["1: 99 (b)"]
  end
  subgraph hija [T hija: tamaño 2]
    h1["1 → 1"]
  end
  subgraph padre [T padre: tamaño 2]
    p0["0 → 1"]
  end
  hija -->|encima de| padre
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class a0,a1 nuevo;
```

El aborto de la hija deshizo el 99 pero no tocó la escritura del padre
(`a` sigue en 2). La suma posterior partió de 1, no de 99.

### 4.3 La hija confirma y el padre aborta: herencia del registro

```text
let a = ref(1) in
  begin
    atomic
      begin
        let b = ref(5) in
          atomic begin set a := 2; set b := 6 end onfail (m) unit end
        end;
        abort("padre")
      end
    onfail (m) unit
    end;
    deref(a)
  end
end
```

| Paso | Qué pasa | Almacén | Pila de transacciones |
|---|---|---|---|
| 1 | abre el padre con 1 celda; `ref(5)` crea la celda 1 (`b`) | `[1, 5]` | `T(1, [])` |
| 2 | abre la hija con 2 celdas; escribe `a` y `b` | `[2, 6]` | `T(2, [1→5, 0→1])`, `T(1, [])` |
| 3 | la hija confirma: el padre **hereda** `0→1`, pero no `1→5`, porque la celda 1 no existía cuando abrió el padre ($1 \geq 1$) | `[2, 6]` | `T(1, [0→1])` |
| 4 | `abort("padre")`: restaura `0→1` y corta el almacén a 1 celda | `[1]` | — |

Resultado: `1`. Lo que la hija confirmó no es definitivo mientras el padre
no confirme. La celda de `b`, creada dentro del padre, desaparece aunque la
hija la haya escrito.

---

## 5. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 2.4–2.5 (sintaxis abstracta y
  `define-datatype`), 3.2–3.4 (ambientes, procedimientos y `letrec`), 4.2
  (referencias explícitas), 5.4 (excepciones) y 7.3 (chequeo de tipos).
- Documentación de SLLGEN incluida en `#lang eopl` de Racket.
- Enunciado del proyecto final TxLang-UV, Septiembre de 2026.
