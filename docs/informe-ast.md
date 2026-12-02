# Informe de AST — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Sebastian Navarrete Rada | 2459562 | juan.sebastian.navarrete@correounivalle.edu.co |
| Samuel Garcia Parra | 2459476 | samuel.parra@correounivalle.edu.co |

Todos los árboles de este informe se generaron con el analizador real del
repositorio (`scan&parse`, en `src/sintaxis.rkt`) y se dibujaron a partir de
lo que devuelve, de modo que los nombres de los nodos son los de los
constructores de `define-datatype`. Los estados del almacén de la sección 4
se obtuvieron ejecutando el motor de transacciones de `src/almacen.rkt`.

---

## 1. Gramática considerada

### 1.1 Especificación léxica

| Token | Forma | Observación |
|-------|-------|-------------|
| `espacio` | espacios en blanco | se descarta (`skip`) |
| `comentario-linea` | `//` hasta el fin de renglón | se descarta |
| `comentario-bloque` | `#\|` ... `\|#` | se descarta; no admite el carácter `\|` adentro |
| `identificador` | letra seguida de letras, dígitos, `-`, `_` o `?` | símbolo |
| `numero` | `42` o `-7` | entero; el guion forma parte del token |
| `flotante` | `3.14` o `-3.14` | flotante; el guion forma parte del token |
| `cadena` | `"..."` | conserva las comillas |
| `caracter` | `'a'` | conserva las comillas |

### 1.2 Gramática y constructores

Los nombres entre paréntesis después de cada producción son los
constructores del datatype que genera `sllgen:make-define-datatypes`. SLLGEN
genera campos posicionales: los nombres de los campos son los que usa
`value-of` donde aparece el constructor y, en los demás casos, nombres
descriptivos.

```bnf
<programa>      ::= { <decl-registro> }* <expresion>
                    un-programa(decls, cuerpo)

<decl-registro> ::= "record" <identificador> "{" { <identificador> ":" <tipo> }*(,) "}"
                    registro-decl(nombre, campos, tipos)

<tipo>          ::= "int"                                   int-tipo()
                ::= "float"                                 float-tipo()
                ::= "bool"                                  bool-tipo()
                ::= "string"                                string-tipo()
                ::= "char"                                  char-tipo()
                ::= "unit"                                  unit-tipo()
                ::= "ref" "(" <tipo> ")"                    ref-tipo(tipo)
                ::= "(" { <tipo> }*(,) "->" <tipo> ")"      proc-tipo(params, retorno)
                ::= <identificador>                         registro-tipo(nombre)

<expresion>     ::= <numero>                                lit-exp(n)
                ::= <flotante>                              flotante-exp(n)
                ::= <cadena>                                cadena-exp(s)
                ::= <caracter>                              caracter-exp(c)
                ::= "true"                                  true-exp()
                ::= "false"                                 false-exp()
                ::= "unit"                                  unit-exp()
                ::= <identificador>                         var-exp(id)
                ::= "let" { <identificador> "=" <expresion> }*(,) "in" <expresion> "end"
                                                            let-exp(ids, exps, cuerpo)
                ::= "ref" "(" <expresion> ")"               ref-exp(e)
                ::= "deref" "(" <expresion> ")"             deref-exp(e)
                ::= "set" <expresion> ":=" <expresion>      set-exp(e1, e2)
                ::= "begin" <expresion> { ";" <expresion> }* "end"
                                                            begin-exp(primera, resto)
                ::= "if" <expresion> "then" <expresion>
                    { "elif" <expresion> "then" <expresion> }*
                    "else" <expresion> "end"                if-exp(c, t, conds, exps, e)
                ::= "while" <expresion> "do" <expresion> "end"
                                                            while-exp(c, cuerpo)
                ::= <primitiva> "(" { <expresion> }*(,) ")" prim-exp(prim, rands)
                ::= "proc" "(" { <identificador> ":" <tipo> }*(,) ")" <expresion> "end"
                                                            proc-exp(ids, tipos, cuerpo)
                ::= "apply" <expresion> "(" { <expresion> }*(,) ")"
                                                            apply-exp(rator, rands)
                ::= "letrec" { <tipo> <identificador>
                               "(" { <identificador> ":" <tipo> }*(,) ")" "=" <expresion> }*
                    "in" <expresion> "end"                  letrec-exp(rtipos, nombres, idss,
                                                                       tiposs, cuerpos, cuerpo)
                ::= "atomic" <expresion> "onfail" "(" <identificador> ")" <expresion> "end"
                                                            atomic-exp(cuerpo, id, manejador)
                ::= "abort" "(" <expresion> ")"             abort-exp(e)
                ::= "new" <identificador> "{" { <identificador> "=" <expresion> }*(,) "}"
                                                            new-exp(nombre, ids, exps)
                ::= "field" "(" <expresion> "," <identificador> ")"
                                                            field-exp(e, campo)

<primitiva>     ::= "+"  suma-prim()        ::= "-"  resta-prim()      ::= "*"  mult-prim()
                ::= "/"  div-prim()         ::= "%"  mod-prim()
                ::= ">"  mayor-prim()       ::= "<"  menor-prim()
                ::= ">=" mayor-igual-prim() ::= "<=" menor-igual-prim()
                ::= "==" igual-prim()       ::= "!=" diferente-prim()
                ::= "and" and-prim()        ::= "or" or-prim()         ::= "not" not-prim()
                ::= "concat" concat-prim()  ::= "length" length-prim()
                ::= "to-string" to-string-prim()   ::= "to-number" to-number-prim()
                ::= "print" print-prim()
```

### 1.3 Decisiones gramaticales

- **`field(e, campo)` y `new`.** El acceso a un campo se escribe con
  paréntesis y no con punto porque `<expresion> "." <identificador>` es
  recursiva por la izquierda y un analizador descendente de un símbolo de
  anticipación no la resuelve. La construcción de un registro empieza con
  `new` porque, sin esa palabra, el analizador no podría distinguir una
  variable de una construcción hasta ver el símbolo que sigue al nombre.
- **Números negativos como un solo token.** `-7` es un `numero` y no una
  resta aplicada a `7`. La primitiva `-` sigue siendo la palabra reservada
  `-` cuando va seguida de `(`: `-(10, 4)` es un `prim-exp` con `resta-prim`.
- **Comentario de bloque.** La especificación léxica de SLLGEN describe
  repeticiones de "cualquier carácter menos uno", y no alcanza para decir
  "hasta la primera aparición de `|#`". Por eso el comentario de bloque se
  define como `#|`, cualquier carácter distinto de `|`, y `|#`, y no admite
  un `|` en su interior.
- **Cadenas y caracteres con comillas.** Los tokens `cadena` y `caracter`
  conservan las comillas en el árbol; `value-of` las quita al evaluar.
- **`elif` como dos listas paralelas.** `if-exp` guarda las pruebas de los
  `elif` en una lista (`conds`) y sus ramas en otra (`exps`), del mismo largo.
- **`begin` separa la primera expresión del resto** (`primera`, `resto`),
  lo que obliga a que el bloque tenga al menos una expresión: `begin end`
  no parsea.
- **Un solo constructor para todas las primitivas.** `prim-exp` lleva un
  constructor de `<primitiva>` sin campos y la lista de argumentos. La
  aridad de cada primitiva no se verifica al parsear sino en el chequeador
  (`aridad-tipos`, en `src/tipos.rkt`) y, en ejecución, en `apply-primitive`.
- **El nombre de un registro también es un tipo** (`registro-tipo`), de
  modo que un campo puede tener como tipo otro registro.
- **Listas que admiten cero elementos.** El enunciado pide una o más
  repeticiones en `let`, `record`, `new`, las primitivas y `letrec`, pero
  `separated-list` y `arbno` de SLLGEN aceptan cero. Se comprobó que
  `let in 1 end`, `record P { } 1`, `new P { }`, `letrec in 1 end` y `+()`
  parsean. Se adoptó como simplificación: el parser acepta esos casos y la
  validación de la aridad de las primitivas queda en el chequeador.

---

## 2. Ejemplos de AST

**Convención de los diagramas.** Cada caja es un nodo del árbol y su primera
línea es el nombre del constructor. Cuando el constructor guarda datos
simples (un número, un identificador, un nombre) aparecen en la segunda línea
de la caja. Las flechas van del padre a los hijos y llevan el nombre del
campo, o el identificador al que corresponde la expresión (por ejemplo, en un
`let-exp` la flecha que va a la expresión ligada a `a` se rotula `a`). La
raíz de todo árbol es `un-programa`, que es lo que devuelve `scan&parse`;
cuando no hay declaraciones de registro solo tiene el hijo `cuerpo`.


### 2.1 Literales

#### Ejemplo 1 — entero negativo

**Expresión concreta:**

```scheme
-7
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["lit-exp<br/>-7"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** El scanner lee `-7` como un solo token `numero` (la especificación léxica admite un guion antes de los dígitos), de modo que el árbol es un único `lit-exp` y no una resta.

---
#### Ejemplo 2 — flotante

**Expresión concreta:**

```scheme
3.14
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["flotante-exp<br/>3.14"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** Los flotantes tienen su propio constructor, `flotante-exp`; un entero y un flotante nunca comparten nodo, y de ahí sale la distinción de tipos en las primitivas.

---
#### Ejemplo 3 — cadena

**Expresión concreta:**

```scheme
"hola"
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["cadena-exp<br/>#quot;hola#quot;"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** `cadena-exp` guarda el token tal como lo entrega el scanner, con sus comillas; `value-of` las quita al evaluar.

---
#### Ejemplo 4 — carácter

**Expresión concreta:**

```scheme
'a'
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["caracter-exp<br/>'a'"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** `caracter-exp` también conserva las comillas simples del token.

---
#### Ejemplo 5 — booleano

**Expresión concreta:**

```scheme
true
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["true-exp"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** `true-exp` no tiene campos: es un constructor sin hijos. `false-exp` es igual.

---
#### Ejemplo 6 — unit

**Expresión concreta:**

```scheme
unit
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["unit-exp"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** `unit-exp` es otra hoja sin campos; es el valor que devuelven `set`, `while` y `print`.

---

### 2.2 Variables

#### Ejemplo 7 — un identificador solo

**Expresión concreta:**

```scheme
x
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["var-exp<br/>x"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** Un identificador es un `var-exp` con el símbolo como único campo. El parser no verifica que esté ligado: eso lo hace `apply-env` al evaluar (y el ambiente de tipos al chequear).

---
#### Ejemplo 8 — identificador con guion, subrayado y signo de pregunta

**Expresión concreta:**

```scheme
saldo-total_2?
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["var-exp<br/>saldo-total_2?"]
  n0 -->|"cuerpo"| n1
```

**Explicación:** El token `identificador` admite letras, dígitos, `-`, `_` y `?` después de la primera letra, así que `saldo-total_2?` es un solo `var-exp` y no una resta.

---
#### Ejemplo 9 — dos variables como argumentos

**Expresión concreta:**

```scheme
+(x, y)
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["prim-exp"]
  n2["suma-prim"]
  n1 -->|"primitiva"| n2
  n3["var-exp<br/>x"]
  n1 -->|"argumento"| n3
  n4["var-exp<br/>y"]
  n1 -->|"argumento"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** Cada variable es una hoja `var-exp`; la búsqueda en el ambiente ocurre en `value-of`, no en el árbol.

---

### 2.3 Comentarios

#### Ejemplo 10 — comentario de línea y de bloque

**Expresión concreta:**

```scheme
// suma dos numeros
#| comentario de bloque |# +(1, 2)
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["prim-exp"]
  n2["suma-prim"]
  n1 -->|"primitiva"| n2
  n3["lit-exp<br/>1"]
  n1 -->|"argumento"| n3
  n4["lit-exp<br/>2"]
  n1 -->|"argumento"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** Los dos comentarios los descarta el scanner (`skip`), así que el árbol es idéntico al de `+(1, 2)`: los comentarios no dejan nodos.

---

### 2.4 let

#### Ejemplo 11 — una ligadura

**Expresión concreta:**

```scheme
let x = 5 in x end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>x"]
  n2["lit-exp<br/>5"]
  n1 -->|"x"| n2
  n3["var-exp<br/>x"]
  n1 -->|"cuerpo"| n3
  n0 -->|"cuerpo"| n1
```

**Explicación:** `let-exp` tiene tres campos: la lista de identificadores (`x`), la lista de expresiones ligadas (un `lit-exp`) y el cuerpo (un `var-exp`). En el diagrama cada expresión ligada cuelga con el nombre de su identificador.

---
#### Ejemplo 12 — dos ligaduras

**Expresión concreta:**

```scheme
let a = 1, b = 2 in +(a, b) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>a, b"]
  n2["lit-exp<br/>1"]
  n1 -->|"a"| n2
  n3["lit-exp<br/>2"]
  n1 -->|"b"| n3
  n4["prim-exp"]
  n5["suma-prim"]
  n4 -->|"primitiva"| n5
  n6["var-exp<br/>a"]
  n4 -->|"argumento"| n6
  n7["var-exp<br/>b"]
  n4 -->|"argumento"| n7
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** Las dos ligaduras son hijos del mismo `let-exp`. El cuerpo es un `prim-exp` cuya primitiva es `suma-prim` y cuyos argumentos son dos `var-exp`.

---
#### Ejemplo 13 — ligaduras en paralelo

**Expresión concreta:**

```scheme
let a = 1 in let a = 2, b = a in b end end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>a"]
  n2["lit-exp<br/>1"]
  n1 -->|"a"| n2
  n3["let-exp<br/>a, b"]
  n4["lit-exp<br/>2"]
  n3 -->|"a"| n4
  n5["var-exp<br/>a"]
  n3 -->|"b"| n5
  n6["var-exp<br/>b"]
  n3 -->|"cuerpo"| n6
  n1 -->|"cuerpo"| n3
  n0 -->|"cuerpo"| n1
```

**Explicación:** El `let` interior liga `a` y `b`. El `var-exp a` de la ligadura de `b` está en el campo de expresiones, no en el cuerpo: se evalúa en el ambiente exterior, así que vale 1 y no 2. El árbol no distingue los dos `a`; la diferencia la produce `value-of`, que extiende el ambiente después de evaluar todas las ligaduras.

---

### 2.5 ref, deref y set

#### Ejemplo 14 — crear una celda

**Expresión concreta:**

```scheme
ref(0)
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["ref-exp"]
  n2["lit-exp<br/>0"]
  n1 -->|"valor"| n2
  n0 -->|"cuerpo"| n1
```

**Explicación:** `ref-exp` tiene un único hijo, la expresión cuyo valor se guarda en la celda nueva.

---
#### Ejemplo 15 — leer una celda

**Expresión concreta:**

```scheme
let c = ref(0) in deref(c) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>c"]
  n2["ref-exp"]
  n3["lit-exp<br/>0"]
  n2 -->|"valor"| n3
  n1 -->|"c"| n2
  n4["deref-exp"]
  n5["var-exp<br/>c"]
  n4 -->|"referencia"| n5
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** El `let-exp` liga `c` a un `ref-exp`; el cuerpo es un `deref-exp` sobre un `var-exp c`.

---
#### Ejemplo 16 — escribir una celda

**Expresión concreta:**

```scheme
let c = ref(0) in set c := +(deref(c), 1) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>c"]
  n2["ref-exp"]
  n3["lit-exp<br/>0"]
  n2 -->|"valor"| n3
  n1 -->|"c"| n2
  n4["set-exp"]
  n5["var-exp<br/>c"]
  n4 -->|"referencia"| n5
  n6["prim-exp"]
  n7["suma-prim"]
  n6 -->|"primitiva"| n7
  n8["deref-exp"]
  n9["var-exp<br/>c"]
  n8 -->|"referencia"| n9
  n6 -->|"argumento"| n8
  n10["lit-exp<br/>1"]
  n6 -->|"argumento"| n10
  n4 -->|"valor"| n6
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** `set-exp` tiene dos hijos: la expresión que produce la referencia (`var-exp c`) y la que produce el valor nuevo, un `prim-exp` que lee la celda con `deref-exp` y le suma 1.

---

### 2.6 begin

#### Ejemplo 17 — secuencia de tres expresiones

**Expresión concreta:**

```scheme
begin 1; 2; 3 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["begin-exp"]
  n2["lit-exp<br/>1"]
  n1 -->|"primera"| n2
  n3["lit-exp<br/>2"]
  n1 -->|"sigue"| n3
  n4["lit-exp<br/>3"]
  n1 -->|"sigue"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** `begin-exp` separa su primera expresión del resto, que es una lista: en el árbol la primera cuelga como `primera` y las otras dos como `sigue`. El valor del bloque es el de la última.

---
#### Ejemplo 18 — secuencia de una sola expresión

**Expresión concreta:**

```scheme
begin 5 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["begin-exp"]
  n2["lit-exp<br/>5"]
  n1 -->|"primera"| n2
  n0 -->|"cuerpo"| n1
```

**Explicación:** El mínimo que admite la gramática: la lista `resto` queda vacía y el nodo solo tiene el hijo `primera`. El bloque vale 5.

---
#### Ejemplo 19 — escribir y leer en secuencia

**Expresión concreta:**

```scheme
let c = ref(0) in begin set c := 1; deref(c) end end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>c"]
  n2["ref-exp"]
  n3["lit-exp<br/>0"]
  n2 -->|"valor"| n3
  n1 -->|"c"| n2
  n4["begin-exp"]
  n5["set-exp"]
  n6["var-exp<br/>c"]
  n5 -->|"referencia"| n6
  n7["lit-exp<br/>1"]
  n5 -->|"valor"| n7
  n4 -->|"primera"| n5
  n8["deref-exp"]
  n9["var-exp<br/>c"]
  n8 -->|"referencia"| n9
  n4 -->|"sigue"| n8
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** La primera expresión del `begin-exp` es el `set-exp` (se evalúa por su efecto) y la que sigue es el `deref-exp`, cuyo valor, 1, es el del bloque.

---

### 2.7 if

#### Ejemplo 20 — condicional con elif

**Expresión concreta:**

```scheme
if true then 1 elif false then 2 else 3 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["if-exp"]
  n2["true-exp"]
  n1 -->|"prueba"| n2
  n3["lit-exp<br/>1"]
  n1 -->|"then"| n3
  n4["false-exp"]
  n1 -->|"prueba elif"| n4
  n5["lit-exp<br/>2"]
  n1 -->|"then elif"| n5
  n6["lit-exp<br/>3"]
  n1 -->|"else"| n6
  n0 -->|"cuerpo"| n1
```

**Explicación:** `if-exp` tiene cinco campos: la prueba, la rama `then`, la lista de pruebas `elif`, la lista de ramas `elif` (dos listas paralelas, del mismo largo) y la rama `else`. Aquí hay un solo `elif`.

---
#### Ejemplo 21 — condicional sin elif

**Expresión concreta:**

```scheme
if true then 1 else 2 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["if-exp"]
  n2["true-exp"]
  n1 -->|"prueba"| n2
  n3["lit-exp<br/>1"]
  n1 -->|"then"| n3
  n4["lit-exp<br/>2"]
  n1 -->|"else"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** Con cero ramas `elif`, las dos listas paralelas quedan vacías y el nodo solo tiene prueba, `then` y `else`. La rama `else` es obligatoria.

---
#### Ejemplo 22 — prueba relacional y ramas de cadena

**Expresión concreta:**

```scheme
if <(1, 2) then "si" else "no" end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["if-exp"]
  n2["prim-exp"]
  n3["menor-prim"]
  n2 -->|"primitiva"| n3
  n4["lit-exp<br/>1"]
  n2 -->|"argumento"| n4
  n5["lit-exp<br/>2"]
  n2 -->|"argumento"| n5
  n1 -->|"prueba"| n2
  n6["cadena-exp<br/>#quot;si#quot;"]
  n1 -->|"then"| n6
  n7["cadena-exp<br/>#quot;no#quot;"]
  n1 -->|"else"| n7
  n0 -->|"cuerpo"| n1
```

**Explicación:** La prueba es un `prim-exp` relacional que debe evaluar a booleano; las dos ramas tienen el mismo tipo (`string`), que es el del condicional.

---

### 2.8 while

#### Ejemplo 23 — ciclo con contador

**Expresión concreta:**

```scheme
let i = ref(0) in while <(deref(i), 3) do set i := +(deref(i), 1) end end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>i"]
  n2["ref-exp"]
  n3["lit-exp<br/>0"]
  n2 -->|"valor"| n3
  n1 -->|"i"| n2
  n4["while-exp"]
  n5["prim-exp"]
  n6["menor-prim"]
  n5 -->|"primitiva"| n6
  n7["deref-exp"]
  n8["var-exp<br/>i"]
  n7 -->|"referencia"| n8
  n5 -->|"argumento"| n7
  n9["lit-exp<br/>3"]
  n5 -->|"argumento"| n9
  n4 -->|"condición"| n5
  n10["set-exp"]
  n11["var-exp<br/>i"]
  n10 -->|"referencia"| n11
  n12["prim-exp"]
  n13["suma-prim"]
  n12 -->|"primitiva"| n13
  n14["deref-exp"]
  n15["var-exp<br/>i"]
  n14 -->|"referencia"| n15
  n12 -->|"argumento"| n14
  n16["lit-exp<br/>1"]
  n12 -->|"argumento"| n16
  n10 -->|"valor"| n12
  n4 -->|"cuerpo"| n10
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** `while-exp` tiene la condición (un `prim-exp` con `menor-prim`) y el cuerpo (un `set-exp`). El ciclo devuelve `unit`; lo que cambia es la celda ligada a `i`.

---
#### Ejemplo 24 — ciclo mínimo

**Expresión concreta:**

```scheme
while false do unit end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["while-exp"]
  n2["false-exp"]
  n1 -->|"condición"| n2
  n3["unit-exp"]
  n1 -->|"cuerpo"| n3
  n0 -->|"cuerpo"| n1
```

**Explicación:** La condición es `false-exp`, así que el cuerpo no se evalúa nunca y el ciclo devuelve `unit`. Es la forma más pequeña que admite la gramática.

---
#### Ejemplo 25 — ciclo con cuerpo de efecto

**Expresión concreta:**

```scheme
while >(1, 2) do print("nunca") end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["while-exp"]
  n2["prim-exp"]
  n3["mayor-prim"]
  n2 -->|"primitiva"| n3
  n4["lit-exp<br/>1"]
  n2 -->|"argumento"| n4
  n5["lit-exp<br/>2"]
  n2 -->|"argumento"| n5
  n1 -->|"condición"| n2
  n6["prim-exp"]
  n7["print-prim"]
  n6 -->|"primitiva"| n7
  n8["cadena-exp<br/>#quot;nunca#quot;"]
  n6 -->|"argumento"| n8
  n1 -->|"cuerpo"| n6
  n0 -->|"cuerpo"| n1
```

**Explicación:** La condición `>(1, 2)` es falsa, de modo que el `print` del cuerpo no se ejecuta. El cuerpo es un `prim-exp` con `print-prim`: `print` es una primitiva más y no una forma sintáctica aparte.

---

### 2.9 Primitivas

#### Ejemplo 26 — aritmética

**Expresión concreta:**

```scheme
+(2, 3)
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["prim-exp"]
  n2["suma-prim"]
  n1 -->|"primitiva"| n2
  n3["lit-exp<br/>2"]
  n1 -->|"argumento"| n3
  n4["lit-exp<br/>3"]
  n1 -->|"argumento"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** Todas las primitivas usan el mismo constructor, `prim-exp`, con dos campos: un constructor de primitiva sin campos (`suma-prim`) y la lista de argumentos.

---
#### Ejemplo 27 — booleanas y relacionales anidadas

**Expresión concreta:**

```scheme
and(<(1, 2), not(false))
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["prim-exp"]
  n2["and-prim"]
  n1 -->|"primitiva"| n2
  n3["prim-exp"]
  n4["menor-prim"]
  n3 -->|"primitiva"| n4
  n5["lit-exp<br/>1"]
  n3 -->|"argumento"| n5
  n6["lit-exp<br/>2"]
  n3 -->|"argumento"| n6
  n1 -->|"argumento"| n3
  n7["prim-exp"]
  n8["not-prim"]
  n7 -->|"primitiva"| n8
  n9["false-exp"]
  n7 -->|"argumento"| n9
  n1 -->|"argumento"| n7
  n0 -->|"cuerpo"| n1
```

**Explicación:** `and-prim` recibe dos argumentos: un `prim-exp` relacional (`menor-prim`) y un `prim-exp` de `not-prim` sobre un `false-exp`. Cada primitiva nueva es un `prim-exp` más abajo en el árbol.

---
#### Ejemplo 28 — cadenas y conversión

**Expresión concreta:**

```scheme
concat("ho", to-string(7))
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["prim-exp"]
  n2["concat-prim"]
  n1 -->|"primitiva"| n2
  n3["cadena-exp<br/>#quot;ho#quot;"]
  n1 -->|"argumento"| n3
  n4["prim-exp"]
  n5["to-string-prim"]
  n4 -->|"primitiva"| n5
  n6["lit-exp<br/>7"]
  n4 -->|"argumento"| n6
  n1 -->|"argumento"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** `concat-prim` recibe una `cadena-exp` y un `prim-exp` de `to-string-prim` aplicado a un `lit-exp`. Es el mismo constructor `prim-exp` para primitivas de cadenas y de conversión.

---

### 2.10 proc y apply

#### Ejemplo 29 — procedimiento con un parámetro tipado

**Expresión concreta:**

```scheme
proc (x: int) +(x, 1) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["proc-exp<br/>x"]
  n2["int-tipo"]
  n1 -->|"x"| n2
  n3["prim-exp"]
  n4["suma-prim"]
  n3 -->|"primitiva"| n4
  n5["var-exp<br/>x"]
  n3 -->|"argumento"| n5
  n6["lit-exp<br/>1"]
  n3 -->|"argumento"| n6
  n1 -->|"cuerpo"| n3
  n0 -->|"cuerpo"| n1
```

**Explicación:** `proc-exp` tiene la lista de parámetros, la lista de sus tipos (cada tipo es un nodo, aquí `int-tipo`) y el cuerpo. El tipo del parámetro va en el árbol porque el chequeador lo necesita.

---
#### Ejemplo 30 — aplicación directa

**Expresión concreta:**

```scheme
apply proc (x: int) +(x, 1) end (41)
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["apply-exp"]
  n2["proc-exp<br/>x"]
  n3["int-tipo"]
  n2 -->|"x"| n3
  n4["prim-exp"]
  n5["suma-prim"]
  n4 -->|"primitiva"| n5
  n6["var-exp<br/>x"]
  n4 -->|"argumento"| n6
  n7["lit-exp<br/>1"]
  n4 -->|"argumento"| n7
  n2 -->|"cuerpo"| n4
  n1 -->|"operador"| n2
  n8["lit-exp<br/>41"]
  n1 -->|"argumento"| n8
  n0 -->|"cuerpo"| n1
```

**Explicación:** `apply-exp` tiene el operador (aquí un `proc-exp` completo) y la lista de argumentos (un `lit-exp`).

---
#### Ejemplo 31 — procedimiento ligado y llamado

**Expresión concreta:**

```scheme
let f = proc (x: int, y: int) -(x, y) end in apply f (10, 3) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>f"]
  n2["proc-exp<br/>x, y"]
  n3["int-tipo"]
  n2 -->|"x"| n3
  n4["int-tipo"]
  n2 -->|"y"| n4
  n5["prim-exp"]
  n6["resta-prim"]
  n5 -->|"primitiva"| n6
  n7["var-exp<br/>x"]
  n5 -->|"argumento"| n7
  n8["var-exp<br/>y"]
  n5 -->|"argumento"| n8
  n2 -->|"cuerpo"| n5
  n1 -->|"f"| n2
  n9["apply-exp"]
  n10["var-exp<br/>f"]
  n9 -->|"operador"| n10
  n11["lit-exp<br/>10"]
  n9 -->|"argumento"| n11
  n12["lit-exp<br/>3"]
  n9 -->|"argumento"| n12
  n1 -->|"cuerpo"| n9
  n0 -->|"cuerpo"| n1
```

**Explicación:** El `let-exp` liga `f` a un `proc-exp` de dos parámetros. El cuerpo es un `apply-exp` cuyo operador es `var-exp f` y cuyos argumentos son dos `lit-exp`.

---

### 2.11 letrec

#### Ejemplo 32 — una función

**Expresión concreta:**

```scheme
letrec int f (n: int) = n in apply f (1) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["letrec-exp<br/>f"]
  n2["int-tipo"]
  n1 -->|"retorno de f"| n2
  n3["int-tipo"]
  n1 -->|"tipo de n (f)"| n3
  n4["var-exp<br/>n"]
  n1 -->|"cuerpo de f"| n4
  n5["apply-exp"]
  n6["var-exp<br/>f"]
  n5 -->|"operador"| n6
  n7["lit-exp<br/>1"]
  n5 -->|"argumento"| n7
  n1 -->|"cuerpo"| n5
  n0 -->|"cuerpo"| n1
```

**Explicación:** `letrec-exp` guarda, por cada función, su tipo de retorno, su nombre, sus parámetros con sus tipos y su cuerpo, y al final el cuerpo del `letrec`. En el diagrama cada dato de la función `f` cuelga con una etiqueta.

---
#### Ejemplo 33 — factorial

**Expresión concreta:**

```scheme
letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["letrec-exp<br/>fact"]
  n2["int-tipo"]
  n1 -->|"retorno de fact"| n2
  n3["int-tipo"]
  n1 -->|"tipo de n (fact)"| n3
  n4["if-exp"]
  n5["prim-exp"]
  n6["igual-prim"]
  n5 -->|"primitiva"| n6
  n7["var-exp<br/>n"]
  n5 -->|"argumento"| n7
  n8["lit-exp<br/>0"]
  n5 -->|"argumento"| n8
  n4 -->|"prueba"| n5
  n9["lit-exp<br/>1"]
  n4 -->|"then"| n9
  n10["prim-exp"]
  n11["mult-prim"]
  n10 -->|"primitiva"| n11
  n12["var-exp<br/>n"]
  n10 -->|"argumento"| n12
  n13["apply-exp"]
  n14["var-exp<br/>fact"]
  n13 -->|"operador"| n14
  n15["prim-exp"]
  n16["resta-prim"]
  n15 -->|"primitiva"| n16
  n17["var-exp<br/>n"]
  n15 -->|"argumento"| n17
  n18["lit-exp<br/>1"]
  n15 -->|"argumento"| n18
  n13 -->|"argumento"| n15
  n10 -->|"argumento"| n13
  n4 -->|"else"| n10
  n1 -->|"cuerpo de fact"| n4
  n19["apply-exp"]
  n20["var-exp<br/>fact"]
  n19 -->|"operador"| n20
  n21["lit-exp<br/>5"]
  n19 -->|"argumento"| n21
  n1 -->|"cuerpo"| n19
  n0 -->|"cuerpo"| n1
```

**Explicación:** El cuerpo de `fact` contiene un `apply-exp` que llama a `var-exp fact`: en el árbol la recursión es solo un nombre; que ese nombre resuelva a la función misma lo logra el ambiente `amb-rec`, no la sintaxis.

---
#### Ejemplo 34 — recursión mutua

**Expresión concreta:**

```scheme
letrec bool even (n: int) = if ==(n, 0) then true else apply odd (-(n, 1)) end bool odd (n: int) = if ==(n, 0) then false else apply even (-(n, 1)) end in apply even (4) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["letrec-exp<br/>even, odd"]
  n2["bool-tipo"]
  n1 -->|"retorno de even"| n2
  n3["int-tipo"]
  n1 -->|"tipo de n (even)"| n3
  n4["if-exp"]
  n5["prim-exp"]
  n6["igual-prim"]
  n5 -->|"primitiva"| n6
  n7["var-exp<br/>n"]
  n5 -->|"argumento"| n7
  n8["lit-exp<br/>0"]
  n5 -->|"argumento"| n8
  n4 -->|"prueba"| n5
  n9["true-exp"]
  n4 -->|"then"| n9
  n10["apply-exp"]
  n11["var-exp<br/>odd"]
  n10 -->|"operador"| n11
  n12["prim-exp"]
  n13["resta-prim"]
  n12 -->|"primitiva"| n13
  n14["var-exp<br/>n"]
  n12 -->|"argumento"| n14
  n15["lit-exp<br/>1"]
  n12 -->|"argumento"| n15
  n10 -->|"argumento"| n12
  n4 -->|"else"| n10
  n1 -->|"cuerpo de even"| n4
  n16["bool-tipo"]
  n1 -->|"retorno de odd"| n16
  n17["int-tipo"]
  n1 -->|"tipo de n (odd)"| n17
  n18["if-exp"]
  n19["prim-exp"]
  n20["igual-prim"]
  n19 -->|"primitiva"| n20
  n21["var-exp<br/>n"]
  n19 -->|"argumento"| n21
  n22["lit-exp<br/>0"]
  n19 -->|"argumento"| n22
  n18 -->|"prueba"| n19
  n23["false-exp"]
  n18 -->|"then"| n23
  n24["apply-exp"]
  n25["var-exp<br/>even"]
  n24 -->|"operador"| n25
  n26["prim-exp"]
  n27["resta-prim"]
  n26 -->|"primitiva"| n27
  n28["var-exp<br/>n"]
  n26 -->|"argumento"| n28
  n29["lit-exp<br/>1"]
  n26 -->|"argumento"| n29
  n24 -->|"argumento"| n26
  n18 -->|"else"| n24
  n1 -->|"cuerpo de odd"| n18
  n30["apply-exp"]
  n31["var-exp<br/>even"]
  n30 -->|"operador"| n31
  n32["lit-exp<br/>4"]
  n30 -->|"argumento"| n32
  n1 -->|"cuerpo"| n30
  n0 -->|"cuerpo"| n1
```

**Explicación:** Un mismo `letrec-exp` declara dos funciones, `even` y `odd`. Cada una aparece como una rama más del nodo, y el cuerpo de cada una nombra a la otra con un `var-exp`.

---

### 2.12 atomic y abort

#### Ejemplo 35 — bloque sin aborto

**Expresión concreta:**

```scheme
atomic 1 onfail (m) 2 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["atomic-exp<br/>m"]
  n2["lit-exp<br/>1"]
  n1 -->|"cuerpo"| n2
  n3["lit-exp<br/>2"]
  n1 -->|"manejador"| n3
  n0 -->|"cuerpo"| n1
```

**Explicación:** `atomic-exp` tiene el cuerpo, el identificador del manejador (`m`, que se muestra en el nodo) y el manejador.

---
#### Ejemplo 36 — aborto con mensaje

**Expresión concreta:**

```scheme
atomic abort("x") onfail (m) m end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["atomic-exp<br/>m"]
  n2["abort-exp"]
  n3["cadena-exp<br/>#quot;x#quot;"]
  n2 -->|"mensaje"| n3
  n1 -->|"cuerpo"| n2
  n4["var-exp<br/>m"]
  n1 -->|"manejador"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** El cuerpo es un `abort-exp` cuyo hijo es la expresión del mensaje (`cadena-exp`). El manejador es un `var-exp m`: dentro del manejador `m` está ligado al mensaje.

---
#### Ejemplo 37 — celda modificada dentro del bloque

**Expresión concreta:**

```scheme
let c = ref(1) in atomic begin set c := 7; deref(c) end onfail (m) 0 end end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["let-exp<br/>c"]
  n2["ref-exp"]
  n3["lit-exp<br/>1"]
  n2 -->|"valor"| n3
  n1 -->|"c"| n2
  n4["atomic-exp<br/>m"]
  n5["begin-exp"]
  n6["set-exp"]
  n7["var-exp<br/>c"]
  n6 -->|"referencia"| n7
  n8["lit-exp<br/>7"]
  n6 -->|"valor"| n8
  n5 -->|"primera"| n6
  n9["deref-exp"]
  n10["var-exp<br/>c"]
  n9 -->|"referencia"| n10
  n5 -->|"sigue"| n9
  n4 -->|"cuerpo"| n5
  n11["lit-exp<br/>0"]
  n4 -->|"manejador"| n11
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** El cuerpo del `atomic-exp` es un `begin-exp` con un `set-exp` y un `deref-exp`. En ejecución, el `deref` ve el 7 tentativo; el árbol solo muestra la estructura, no la transacción.

---
#### Ejemplo 38 — bloques anidados

**Expresión concreta:**

```scheme
atomic atomic abort("h") onfail (m) abort("m2") end onfail (m) m end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["atomic-exp<br/>m"]
  n2["atomic-exp<br/>m"]
  n3["abort-exp"]
  n4["cadena-exp<br/>#quot;h#quot;"]
  n3 -->|"mensaje"| n4
  n2 -->|"cuerpo"| n3
  n5["abort-exp"]
  n6["cadena-exp<br/>#quot;m2#quot;"]
  n5 -->|"mensaje"| n6
  n2 -->|"manejador"| n5
  n1 -->|"cuerpo"| n2
  n7["var-exp<br/>m"]
  n1 -->|"manejador"| n7
  n0 -->|"cuerpo"| n1
```

**Explicación:** Un `atomic-exp` dentro de otro. El manejador del interior es un `abort-exp`: como se evalúa después de revertir la hija y fuera de ella, ese aborto lo atrapa el `atomic-exp` exterior, cuyo manejador devuelve `m2`. La traza con almacén de este caso está en la sección 4.4.

---

### 2.13 Registros

#### Ejemplo 39 — declarar y construir

**Expresión concreta:**

```scheme
record P { x: int, y: bool } new P { x = 1, y = true }
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["registro-decl<br/>P<br/>x, y"]
  n2["int-tipo"]
  n1 -->|"x"| n2
  n3["bool-tipo"]
  n1 -->|"y"| n3
  n0 -->|"declaración"| n1
  n4["new-exp<br/>P<br/>x, y"]
  n5["lit-exp<br/>1"]
  n4 -->|"x"| n5
  n6["true-exp"]
  n4 -->|"y"| n6
  n0 -->|"cuerpo"| n4
```

**Explicación:** `un-programa` tiene dos hijos: la lista de declaraciones (`registro-decl`, con el nombre `P`, sus campos y el tipo de cada uno) y la expresión (`new-exp`, con el nombre del registro, los campos dados y una expresión por campo).

---
#### Ejemplo 40 — acceder a un campo

**Expresión concreta:**

```scheme
record P { x: int } let p = new P { x = 1 } in field(p, x) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["registro-decl<br/>P<br/>x"]
  n2["int-tipo"]
  n1 -->|"x"| n2
  n0 -->|"declaración"| n1
  n3["let-exp<br/>p"]
  n4["new-exp<br/>P<br/>x"]
  n5["lit-exp<br/>1"]
  n4 -->|"x"| n5
  n3 -->|"p"| n4
  n6["field-exp<br/>x"]
  n7["var-exp<br/>p"]
  n6 -->|"registro"| n7
  n3 -->|"cuerpo"| n6
  n0 -->|"cuerpo"| n3
```

**Explicación:** `field-exp` tiene la expresión que produce el registro (`var-exp p`) y el nombre del campo (`x`, que se muestra en el nodo). Se escribe `field(p, x)` y no con punto para evitar la recursión por la izquierda.

---
#### Ejemplo 41 — campo con celda mutable

**Expresión concreta:**

```scheme
record C { saldo: ref(int) } let c = new C { saldo = ref(5) } in set field(c, saldo) := 9 end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["registro-decl<br/>C<br/>saldo"]
  n2["ref-tipo"]
  n3["int-tipo"]
  n2 -->|"tipo"| n3
  n1 -->|"saldo"| n2
  n0 -->|"declaración"| n1
  n4["let-exp<br/>c"]
  n5["new-exp<br/>C<br/>saldo"]
  n6["ref-exp"]
  n7["lit-exp<br/>5"]
  n6 -->|"valor"| n7
  n5 -->|"saldo"| n6
  n4 -->|"c"| n5
  n8["set-exp"]
  n9["field-exp<br/>saldo"]
  n10["var-exp<br/>c"]
  n9 -->|"registro"| n10
  n8 -->|"referencia"| n9
  n11["lit-exp<br/>9"]
  n8 -->|"valor"| n11
  n4 -->|"cuerpo"| n8
  n0 -->|"cuerpo"| n4
```

**Explicación:** El campo `saldo` tiene tipo `ref-tipo` sobre `int-tipo` en la declaración y se construye con un `ref-exp`. El `set-exp` escribe en la celda que el campo guarda: el registro es inmutable, la celda no.

---

### 2.14 Tipos

#### Ejemplo 42 — tipo ref en un parámetro

**Expresión concreta:**

```scheme
proc (r: ref(int)) deref(r) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["proc-exp<br/>r"]
  n2["ref-tipo"]
  n3["int-tipo"]
  n2 -->|"tipo"| n3
  n1 -->|"r"| n2
  n4["deref-exp"]
  n5["var-exp<br/>r"]
  n4 -->|"referencia"| n5
  n1 -->|"cuerpo"| n4
  n0 -->|"cuerpo"| n1
```

**Explicación:** El tipo del parámetro es un `ref-tipo` cuyo hijo es `int-tipo`. Los tipos son un datatype aparte (`tipo`) y por eso son nodos del árbol igual que las expresiones.

---
#### Ejemplo 43 — registro y procedimiento como tipos

**Expresión concreta:**

```scheme
record A { x: int } record B { a: A, op: (int, bool -> unit) } 1
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["registro-decl<br/>A<br/>x"]
  n2["int-tipo"]
  n1 -->|"x"| n2
  n0 -->|"declaración"| n1
  n3["registro-decl<br/>B<br/>a, op"]
  n4["registro-tipo<br/>A"]
  n3 -->|"a"| n4
  n5["proc-tipo"]
  n6["int-tipo"]
  n5 -->|"parámetro"| n6
  n7["bool-tipo"]
  n5 -->|"parámetro"| n7
  n8["unit-tipo"]
  n5 -->|"retorno"| n8
  n3 -->|"op"| n5
  n0 -->|"declaración"| n3
  n9["lit-exp<br/>1"]
  n0 -->|"cuerpo"| n9
```

**Explicación:** `B` declara un campo de tipo registro (`registro-tipo A`: el nombre de un registro también es un tipo) y uno de tipo procedimiento (`proc-tipo`, con la lista de tipos de los parámetros y el tipo de retorno).

---
#### Ejemplo 44 — tipos en letrec

**Expresión concreta:**

```scheme
letrec bool f (n: int, r: ref(int)) = true in apply f (1, ref(2)) end
```

**AST:**

```mermaid
graph TD
  n0["un-programa"]
  n1["letrec-exp<br/>f"]
  n2["bool-tipo"]
  n1 -->|"retorno de f"| n2
  n3["int-tipo"]
  n1 -->|"tipo de n (f)"| n3
  n4["ref-tipo"]
  n5["int-tipo"]
  n4 -->|"tipo"| n5
  n1 -->|"tipo de r (f)"| n4
  n6["true-exp"]
  n1 -->|"cuerpo de f"| n6
  n7["apply-exp"]
  n8["var-exp<br/>f"]
  n7 -->|"operador"| n8
  n9["lit-exp<br/>1"]
  n7 -->|"argumento"| n9
  n10["ref-exp"]
  n11["lit-exp<br/>2"]
  n10 -->|"valor"| n11
  n7 -->|"argumento"| n10
  n1 -->|"cuerpo"| n7
  n0 -->|"cuerpo"| n1
```

**Explicación:** El `letrec-exp` lleva tres tipos de la función `f`: el de retorno (`bool-tipo`) y los de sus dos parámetros (`int-tipo` y `ref-tipo`). El chequeador agrega el tipo de `f` al ambiente de tipos antes de revisar el cuerpo.

---

## 3. Traza de evaluación y cadena de ambientes

El enunciado pide diagramas de cadenas de ambientes (sección 4, regla 11) y
trazas de las transacciones anidadas (la de las transacciones está en las
secciones 4.3 y 4.4). Aquí se traza un `let` anidado y una función de
`letrec`, que son los dos casos en los que la forma del ambiente cambia.
Notación: $\rho_0$ es `empty-env` (el ambiente con el que `interpretar` llama
a `value-of`), `extend-env` es `amb-extendido` y `extend-env-rec` es
`amb-rec`.

### 3.1 `let` anidado

**Expresión a evaluar:**

```scheme
let x = 3 in
  let y = +(x, 1) in
    *(x, y)
  end
end
```

**Ambiente inicial:** $\rho_0 = [\,]$ (`amb-vacio`). El resultado es `12`.

**Pasos de la traza:**

1. $\text{value-of}(\texttt{let x = 3 in } e_2 \texttt{ end},\, \rho_0)$, donde $e_2$ es el `let` interior.
2. $\quad \rightarrow$ las ligaduras se evalúan en $\rho_0$: $\text{value-of}(3, \rho_0) = 3$.
3. $\quad \rightarrow \rho_1 = \text{extend-env}((x), (3), \rho_0) = [\,x = 3\,]$.
4. $\quad \rightarrow \text{value-of}(e_2, \rho_1)$.
5. $\quad\quad \rightarrow$ la ligadura de `y`, en $\rho_1$: $\text{value-of}(\texttt{+(x, 1)}, \rho_1)$ evalúa `x` con $\text{apply-env}(\rho_1, x) = 3$, evalúa `1`, y $\text{apply-primitive}(+, (3\ 1)) = 4$.
6. $\quad\quad \rightarrow \rho_2 = \text{extend-env}((y), (4), \rho_1) = [\,y = 4,\ x = 3\,]$.
7. $\quad\quad \rightarrow \text{value-of}(\texttt{*(x, y)}, \rho_2)$: $\text{apply-env}(\rho_2, x)$ no encuentra `x` en el primer marco (que solo liga `y`) y sigue al padre $\rho_1$, donde vale 3; $\text{apply-env}(\rho_2, y) = 4$.
8. $\quad\quad \rightarrow \text{apply-primitive}(*, (3\ 4)) = 12$.

**Diagrama de la cadena de ambientes:**

```mermaid
graph LR
  E2["ρ_2 = amb-extendido<br/>y = 4"] -->|extiende| E1["ρ_1 = amb-extendido<br/>x = 3"]
  E1 -->|extiende| V["ρ_0 = empty-env"]
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

### 3.2 `letrec`: el ambiente recursivo

**Expresión a evaluar:**

```scheme
letrec int f (n: int) = n in apply f (1) end
```

**Ambiente inicial:** $\rho_0 = [\,]$. El resultado es `1`.

**Pasos de la traza:**

1. $\text{value-of}(\texttt{letrec int f (n: int) = n in apply f (1) end},\, \rho_0)$.
2. $\quad \rightarrow \rho_1 = \text{extend-env-rec}((f), ((n)), (\texttt{n}), \rho_0)$, un `amb-rec` que guarda los nombres, los parámetros y los **cuerpos** (expresiones, no clausuras) de las funciones; aquí el cuerpo de `f` es la expresión `n`.
3. $\quad \rightarrow \text{value-of}(\texttt{apply f (1)}, \rho_1)$.
4. $\quad\quad \rightarrow \text{value-of}(f, \rho_1) = \text{apply-env}(\rho_1, f)$: encuentra `f` en el `amb-rec` y **arma la clausura en ese momento** con el propio $\rho_1$ como ambiente: $\text{proc-val}((n), n, \rho_1)$. Así la función se ve a sí misma y a las demás del grupo.
5. $\quad\quad \rightarrow$ los argumentos, en $\rho_1$: $\text{value-of}(1, \rho_1) = 1$.
6. $\quad\quad \rightarrow \text{aplicar-proc}$: $\rho_2 = \text{extend-env}((n), (1), \rho_1)$ y $\text{value-of}(n, \rho_2) = 1$.

**Diagrama de la cadena de ambientes:**

```mermaid
graph LR
  E2["ρ_2 = amb-extendido<br/>n = 1"] -->|extiende| E1["ρ_1 = amb-rec<br/>f: parámetros (n), cuerpo n"]
  E1 -->|extiende| V["ρ_0 = empty-env"]
  C["clausura de f<br/>proc-val((n), n, ρ_1)"] -.->|"su ambiente es"| E1
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

---

## 4. Estado del almacén en una transacción

Convenciones. El almacén es una lista de celdas; la posición de una celda es
su referencia. Al entrar a un bloque `atomic`, el motor apila una transacción
con dos datos: el **tamaño** que tenía el almacén y un **diario** con el valor
anterior de cada celda, que se anota en la primera escritura que el bloque
hace sobre una celda que ya existía al entrar (`tx-anotar!`, llamada desde
`setref!`). Revertir restaura el diario y recorta el almacén a ese tamaño
(`revertir-transaccion!`), y por eso desaparecen las celdas creadas adentro.
Si un bloque hijo termina bien, `confirmar-transaccion!` pasa al padre las
anotaciones que el padre aún no tenía (`tx-fusionar`), de modo que un aborto
posterior del padre también deshace lo que la hija confirmó.

### 4.1 Variante simplificada del ejemplo 3 del anexo

**Programa:**

```text
let saldo = ref(100) in
  begin
    atomic
      begin set saldo := -(deref(saldo), 150); abort("fondos insuficientes") end
    onfail (m) -1
    end;
    deref(saldo)
  end
end
```

Es el ejemplo 3 del anexo sin el `if` ni el `print` del manejador, para que
los diagramas queden pequeños. Devuelve `100`: el bloque devuelve `-1` por el
manejador, pero la celda volvió a su valor de entrada.

**Antes de entrar al bloque:**

```mermaid
graph LR
  subgraph almacen_0 ["Almacén al entrar (tamaño 1, pila de transacciones vacía)"]
    c0["0: 100"]
  end
```

**Dentro del bloque, con las escrituras hechas:**

```mermaid
graph LR
  subgraph almacen_1 ["Almacén dentro del bloque"]
    d0["0: -50"]
  end
  subgraph diario ["Registro de la transacción (tamaño al entrar: 1)"]
    r0["0 → 100"]
  end
  d0 -.->|"su valor anterior está en"| r0
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class d0 nuevo;
```

**Después de revertir:**

```mermaid
graph LR
  subgraph almacen_2 ["Almacén tras revertir (tamaño 1, pila vacía)"]
    e0["0: 100"]
  end
```

**Explicación:** el bloque escribió la celda 0 una vez (de 100 a -50). Esa
fue la primera escritura de la transacción sobre una celda que existía al
entrar, así que el registro guardó `0 → 100`. Dentro del bloque `deref` ve el
-50 porque la reversión ocurre al final, no durante. Al evaluar `abort`, el
motor restaura la celda 0 con el valor del registro y recorta el almacén al
tamaño de entrada (1), y por eso el almacén queda idéntico al de antes.
Después se evalúa el manejador, ya fuera de la transacción.

### 4.2 Variante: el bloque crea una celda

**Programa:**

```text
let saldo = ref(100) in
  begin
    atomic
      begin
        set saldo := -(deref(saldo), 150);
        ref(7);
        abort("fondos insuficientes")
      end
    onfail (m) -1
    end;
    deref(saldo)
  end
end
```

Devuelve `100` y deja el almacén con una sola celda.

**Antes de entrar al bloque:**

```mermaid
graph LR
  subgraph almacen_0 ["Almacén al entrar (tamaño 1)"]
    c0["0: 100"]
  end
```

**Dentro del bloque, con las escrituras hechas:**

```mermaid
graph LR
  subgraph almacen_1 ["Almacén dentro del bloque"]
    d0["0: -50"]
    d1["1: 7 (celda creada adentro)"]
  end
  subgraph diario ["Registro de la transacción (tamaño al entrar: 1)"]
    r0["0 → 100"]
  end
  d0 -.->|"su valor anterior está en"| r0
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class d0,d1 nuevo;
```

**Después de revertir:**

```mermaid
graph LR
  subgraph almacen_2 ["Almacén tras revertir (tamaño 1)"]
    e0["0: 100"]
  end
```

**Explicación:** además de escribir la celda 0, el bloque reservó la celda 1
con `ref(7)`. El registro no guarda nada de la celda 1: no existía al entrar
(su posición, 1, no es menor que el tamaño de entrada, 1), así que no hay un
valor anterior que recordar. Al revertir se restaura la celda 0 y el recorte
al tamaño 1 hace desaparecer la celda 1: ninguna referencia válida puede
apuntar a ella después.

### 4.3 Transacciones anidadas: traza del ejemplo 4 del anexo

**Programa:**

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

Imprime `la hija falla`, `2` y `11`. La pila se muestra con el tope primero; cada
transacción es (tamaño al entrar, diario).

| Paso | Almacén (celda 0, celda 1) | Pila de transacciones |
|------|----------------------------|-----------------------|
| `a = ref(1), b = ref(1)` | 1, 1 | vacía |
| abre el bloque padre | 1, 1 | (2, ∅) |
| padre: `set a := 2` | 2, 1 | (2, {0 → 1}) |
| abre el bloque hijo | 2, 1 | (2, ∅), (2, {0 → 1}) |
| hija: `set b := 99` | 2, 99 | (2, {1 → 1}), (2, {0 → 1}) |
| hija: `abort`, revierte | 2, 1 | (2, {0 → 1}) |
| manejador de la hija: `print(m)` | 2, 1 | (2, {0 → 1}) |
| padre: `set b := +(deref(b), 10)` | 2, 11 | (2, {1 → 1, 0 → 1}) |
| el padre termina bien y confirma | 2, 11 | vacía |

El aborto de la hija deshizo el 99 (usó su propio diario) pero no tocó el `2`
del padre, y la suma posterior partió de 1. Como el padre confirmó y ya no
tiene a nadie encima, su diario se descarta.

**La pila en el momento de la escritura de la hija:**

```mermaid
graph LR
  subgraph pila ["Pila de transacciones (tope a la izquierda)"]
    H["hija<br/>tamaño 2<br/>diario: 1 → 1"] --> P["padre<br/>tamaño 2<br/>diario: 0 → 1"]
  end
  subgraph almacen ["Almacén en ese momento"]
    a0["0: 2"]
    a1["1: 99"]
  end
  H -.->|"deshace"| a1
  P -.->|"deshace"| a0
```

### 4.4 Un aborto dentro de un manejador lo atrapa el padre

**Programa:**

```text
let a = ref(0) in
  begin
    atomic
      begin
        set a := 1;
        atomic
          begin set a := 2; abort("h") end
        onfail (m) abort("m2")
        end
      end
    onfail (m) print(m)
    end;
    deref(a)
  end
end
```

Imprime `m2` y devuelve `0`. El árbol del anidamiento está en el ejemplo 38.
La pila se muestra con el tope primero; cada transacción es (tamaño al
entrar, diario).

| Paso | Almacén (celda 0) | Pila de transacciones |
|------|-------------------|-----------------------|
| `a = ref(0)` | 0 | vacía |
| abre el bloque padre | 0 | (1, ∅) |
| padre: `set a := 1` | 1 | (1, {0 → 0}) |
| abre el bloque hijo | 1 | (1, ∅), (1, {0 → 0}) |
| hija: `set a := 2` | 2 | (1, {0 → 1}), (1, {0 → 0}) |
| hija: `abort("h")`, revierte | 1 | (1, {0 → 0}) |
| manejador de la hija: `abort("m2")` | 1 | (1, {0 → 0}) |
| el padre atrapa ese aborto y revierte | 0 | vacía |
| manejador del padre: `print(m)` escribe `m2` | 0 | vacía |

**Explicación:** el manejador de la hija se evalúa después de revertirla, así
que la hija ya no está en la pila; el `abort("m2")` que contiene ocurre con el
padre todavía abierto y por eso lo atrapa el padre. Al revertir el padre se
restaura la celda 0 con su diario (`0 → 0`), incluida la escritura `set a := 1`
que el padre había hecho antes de abrir la hija. El `deref(a)` final lee 0. Si
el `abort("m2")` estuviera fuera de todo bloque `atomic`, el programa se
detendría con un error.

---

## 5. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 2.4 y 2.5 (tipos de datos recursivos y
  sintaxis abstracta), 2.2 (ambientes), 3.2 a 3.4 (`let`, procedimientos y
  `letrec`), 4.2 (almacén y referencias explícitas), 7.3 (chequeo de tipos).
- Enunciado del proyecto final de TxLang-UV, Universidad del Valle, 2026
  (secciones 2 a 4 y anexo de ejemplos).
- Código del repositorio: `src/sintaxis.rkt`, `src/ambiente.rkt`,
  `src/almacen.rkt` y `src/interprete.rkt`.
