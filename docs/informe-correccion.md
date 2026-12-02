# Informe de corrección — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Sebastian Navarrete Rada | 2459562 | juan.sebastian.navarrete@correounivalle.edu.co |
| Samuel Garcia Parra | 2459476 | samuel.parra@correounivalle.edu.co |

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

### 1.3 Convenciones de este informe

- **Corrección relativa.** Las funciones de `src/interprete.rkt` se
  analizan suponiendo que `value-of` es correcto sobre las
  subexpresiones (hipótesis de inducción sobre el árbol de sintaxis). Lo que
  se demuestra es que cada función combina bien los resultados de las
  subexpresiones.
- **Errores.** Una llamada a `eopl:error` detiene el programa: se escribe
  $\bot_{err}$ y no tiene continuación. Un aborto de TxLang-UV, en cambio, es
  una excepción de Racket que atrapa el bloque `atomic` más interno que esté
  evaluando su cuerpo.
- **Terminación.** La evaluación de un programa de TxLang-UV puede no
  terminar (`while`, recursión), así que "termina" para las funciones de
  `value-of` es siempre condicional: *si* las subevaluaciones terminan. Las
  funciones auxiliares sobre listas sí terminan siempre y se prueba con una
  medida decreciente.
- **Notación del almacén.** Un almacén $\sigma$ es una lista finita de
  valores; $\lvert\sigma\rvert$ es su longitud, $\sigma(\ell)$ el valor de la celda
  $\ell$ (con $0 \le \ell < \lvert\sigma\rvert$), $\sigma[\ell \mapsto v]$ el almacén que
  difiere de $\sigma$ solo en la celda $\ell$, que pasa a valer $v$, y
  $\sigma{\restriction}_n$ los primeros $n$ elementos de $\sigma$.
- **Transacciones.** Una *transacción* es un par $\langle n, J \rangle$ donde
  $n$ es el tamaño del almacén al abrirla y $J$ (el *diario*) es una lista de
  pares $(\ell, v)$ con claves $\ell$ distintas entre sí. $\mathrm{dom}(J)$ es el
  conjunto de claves y $J(\ell)$ el valor asociado. El estado de ejecución es
  un par $\langle\sigma, \Theta\rangle$, con $\Theta$ la pila de transacciones
  abiertas (tope a la izquierda, `the-transacciones` en `src/almacen.rkt`).

---

## 2. Funciones analizadas

### 2.1 Corrección de `apply-env` (ambiente)

**Especificación.**

- **Tipo:** `apply-env : ambiente × símbolo -> valor`
- **Pre-condición:** $\rho$ es un ambiente construido con `amb-vacio`, `amb-extendido` y
  `amb-rec`, y en cada marco las listas de identificadores y de valores (o de
  parámetros y cuerpos) tienen el mismo largo.
- **Post-condición:** $r = \mathrm{Lk}(\rho, x)$, donde $\mathrm{Lk}$ se define por
  recursión sobre $\rho$:

$$
\mathrm{Lk}(\texttt{vacio}, x) = \bot_{err}
$$

$$
\mathrm{Lk}(\texttt{ext}(ids, vals, \rho'), x) =
\begin{cases}
vals_i & \text{si } i \text{ es el primer índice con } ids_i = x\\
\mathrm{Lk}(\rho', x) & \text{si } x \notin ids
\end{cases}
$$

$$
\mathrm{Lk}(\rho_r, x) \;\text{con}\; \rho_r = \texttt{rec}(nombres, params, cuerpos, \rho') =
\begin{cases}
\texttt{proc-val}(params_i, cuerpos_i, \rho_r) & \text{si } i \text{ es el primer índice con } nombres_i = x\\
\mathrm{Lk}(\rho', x) & \text{si } x \notin nombres
\end{cases}
$$

**Código** (`src/ambiente.rkt`).

```racket
(define posicion
  (lambda (x lista)
    (let ciclo ((l lista) (i 0))
      (cond ((null? l) #f)
            ((eqv? (car l) x) i)
            (else (ciclo (cdr l) (+ i 1)))))))

(define apply-env
  (lambda (amb id)
    (cases ambiente amb
      (amb-vacio ()
        (eopl:error 'apply-env "variable no ligada: ~s" id))
      (amb-extendido (ids vals padre)
        (let ((pos (posicion id ids)))
          (if pos (list-ref vals pos) (apply-env padre id))))
      (amb-rec (nombres params cuerpos padre)
        (let ((pos (posicion id nombres)))
          (if pos
              (proc-val (list-ref params pos) (list-ref cuerpos pos) amb)
              (apply-env padre id)))))))
```

**Estrategia de demostración:** inducción estructural sobre $\rho$ (el
datatype `ambiente` tiene tres constructores), con un lema previo sobre
`posicion`.

**Lema P.** `posicion(x, l)` devuelve el menor índice $i$ con $l_i = x$, o `#f` si
$x \notin l$.

*Demostración.* Por inducción sobre $\lvert l\rvert$ (el ciclo `ciclo` mantiene
el índice $i$ de la cabeza de la lista restante). Si $l = []$ no hay
elementos y devuelve `#f`. Si la cabeza es $x$, devuelve el índice actual, que
es el menor porque todos los anteriores ya se descartaron. Si no, el ciclo
continúa con la cola e $i+1$, y por hipótesis de inducción devuelve el menor
índice de la cola (más el desplazamiento) o `#f`. $\square$

**Demostración.**

- **Caso base** ($\rho$ = `amb-vacio`): `apply-env` reporta `eopl:error`, igual que
  $\mathrm{Lk}(\texttt{vacio}, x) = \bot_{err}$.
- **Caso `amb-extendido`:** por el Lema P, `pos` es el primer índice de $x$ en
  $ids$ o `#f`. Si `pos` es un índice $i$, el resultado es `(list-ref vals i)`
  $= vals_i$; la pre-condición garantiza que $vals$ tiene al menos $i+1$
  elementos. Si es `#f`, el resultado es `(apply-env padre id)`, que por
  hipótesis de inducción (`padre` es subestructura de $\rho$) es
  $\mathrm{Lk}(\rho', x)$.
- **Caso `amb-rec`:** análogo, con una diferencia: si $x = nombres_i$, el
  resultado no es un valor guardado sino la clausura
  `proc-val(params_i, cuerpos_i, amb)`, armada en ese momento con el propio ambiente `amb`
  como ambiente de la clausura. Eso coincide con $\mathrm{Lk}(\rho_r, x)$. Si
  $x \notin nombres$, se delega en `padre` y se aplica la hipótesis de inducción.
- **Terminación.** Cada llamada recursiva es sobre `padre`, una subestructura
  estricta; la medida es la altura del ambiente, que es finita y
  estrictamente decreciente. Los ambientes son árboles finitos: la clausura de
  `letrec` se arma *al buscar* y contiene a $\rho$, pero no modifica la
  estructura de $\rho$, así que no se construyen ciclos.

**Corolario (sombra).** Si $\rho' = \texttt{ext}(ids, vals, \rho)$ y $x = ids_i$ con $i$
el primer índice, entonces $\texttt{apply-env}(\rho', x) = vals_i$ para
cualquier $\rho$; y si $x \notin ids$, $\texttt{apply-env}(\rho', x) = \texttt{apply-env}(\rho, x)$.
La ligadura más reciente tiene prioridad sobre las anteriores.

**Conclusión:** `apply-env` implementa $\mathrm{Lk}$ y es correcta respecto a su
especificación.

---

### 2.2 Corrección de `evaluar-if`

**Especificación.**

- **Tipo:** `evaluar-if : expresión × expresión × lista(expresión) × lista(expresión) × expresión × ambiente -> valor`
  (prueba, rama `then`, pruebas `elif`, ramas `elif`, rama `else`).
- **Pre-condición:** las listas `conds` y `exps` tienen el mismo largo $n$.
- **Post-condición:** sea $p_0$ el valor de la prueba y $p_1,\dots,p_n$ los de las
  pruebas `elif`, evaluadas en orden y solo hasta la primera verdadera. Si
  algún $p_i$ evaluado no es booleano, el resultado es $\bot_{err}$ (`eopl:error`).
  Si no, el resultado es el valor de la rama del primer $p_i$ verdadero y, si
  ninguno lo es, el de la rama `else`.

**Código** (`src/interprete.rkt`).

```racket
(define evaluar-if
  (lambda (c t conds exps e amb)
    (let ((p (value-of c amb)))
      (cases valor p
        (bool-val (b)
          (cond (b (value-of t amb))
                ((null? conds) (value-of e amb))
                (else (evaluar-if (car conds) (car exps)
                                  (cdr conds) (cdr exps) e amb))))
        (else (eopl:error 'if "la prueba debe ser booleana y llegó ~s"
                          (valor->texto p)))))))
```

**Estrategia de demostración:** inducción sobre $n = \lvert\texttt{conds}\rvert$.

**Demostración.**

- **Caso base** ($n = 0$): se evalúa la prueba $p_0$. Si no es booleana, hay error,
  como pide la especificación, y solo en ese caso (el `cases` tiene un único
  `else`, que es no-booleano). Si es `#t`, devuelve `value-of t`. Si es `#f`,
  `conds` es vacía y devuelve `value-of e`. Coincide con la especificación.
- **Caso inductivo** ($n > 0$): se evalúa $p_0$. Si no es booleana, error. Si es
  `#t`, devuelve `value-of t` (no se evalúa ninguna otra prueba). Si es `#f`,
  llama a `evaluar-if` con la primera `elif` como nueva prueba y con
  $n-1$ pares restantes: por hipótesis de inducción esa llamada cumple la
  especificación para $p_1,\dots,p_n$. Eso es exactamente el resto de la
  especificación.
- **Terminación.** En cada llamada recursiva `conds` pierde un elemento: la
  medida $n$ decrece estrictamente y está acotada por 0. Cada llamada evalúa a lo
  sumo una prueba, y se asume que `value-of` termina sobre las subexpresiones.

**Conclusión:** `evaluar-if` es correcta respecto a su especificación, incluido el
reporte de error con `eopl:error` cuando una prueba (la de `if` o la de
cualquier `elif`) no es booleana.

---

### 2.3 Corrección de `evaluar-while` (iterativa)

**Especificación.**

- **Tipo:** `evaluar-while : expresión × expresión × ambiente -> valor`
- **Post-condición.** Sea $\sigma_0$ el almacén de entrada y, mientras la
  condición sea verdadera, sea $\sigma_{k+1}$ el almacén que deja evaluar el
  cuerpo desde el que dejó $\sigma_k$ la condición. Si la condición no es
  booleana en alguna prueba, el resultado es $\bot_{err}$. Si en la prueba número
  $k$ vale `#f`, el resultado es `unit-val` y el almacén es el que quedó tras
  $k$ iteraciones completas.

**Código.**

```racket
(define evaluar-while
  (lambda (c cuerpo amb)
    (let ((p (value-of c amb)))
      (cases valor p
        (bool-val (b)
          (if b
              (begin (value-of cuerpo amb)
                     (evaluar-while c cuerpo amb))
              (unit-val)))
        (else (eopl:error 'while "la condición debe ser booleana y llegó ~s"
                          (valor->texto p)))))))
```

**Estrategia de demostración:** iteración con invariante (la recursión es de
cola, así que es un ciclo). Siguiendo la sección 1.2:

- **Estado:** $s = (\sigma, \Theta)$, el almacén y la pila de transacciones, y el
  ambiente $\rho$ fijo.
- **Estado inicial:** $s_0$ = el estado al entrar.
- **es-final?($s$):** la condición evaluada en $s$ da `#f`.
- **transformar($s$):** el estado que deja evaluar el cuerpo desde el estado que
  dejó la condición.
- **Invariante $\mathrm{Inv}(s_k)$:** $s_k$ es el estado resultante de $k$ iteraciones
  completas (condición verdadera y cuerpo evaluado), todas desde $s_0$.

**Demostración.**

1. $\mathrm{Inv}(s_0)$: cero iteraciones completas. Se cumple por definición.
2. Si $\mathrm{Inv}(s_k)$ y la condición evaluada en $s_k$ da `#t`, `evaluar-while`
   evalúa el cuerpo y se llama a sí misma con el estado resultante, que es
   $s_{k+1}$: $\mathrm{Inv}(s_{k+1})$. Si la condición no es booleana, el único camino
   es el `else` del `cases`: error, que es lo que pide la especificación.
3. Si $\mathrm{Inv}(s_k)$ y la condición da `#f`, devuelve `(unit-val)` y no toca el
   almacén: la respuesta es `unit` con el estado tras $k$ iteraciones.
4. **Terminación.** No es total: `while true do unit end` no termina, y es lo
   correcto. Se demuestra terminación para cada ciclo concreto con una
   función de cota. En el ejemplo 10 del anexo, `pedido` toma valores en
   $\mathbb{N}$ y cada iteración que no aborta lo reduce en 1, y el ciclo sale
   cuando vale 0: la cota $\texttt{deref(pedido)} \in \mathbb{N}$ decrece
   estrictamente, así que a lo más hay 10 iteraciones. Si una iteración
   aborta, el ciclo termina de inmediato por la excepción.

**Conclusión:** `evaluar-while` es parcialmente correcta para todo ciclo y
termina siempre que exista una cota sobre $\mathbb{N}$ como la anterior. Devuelve `unit`,
como pide el enunciado.

---

### 2.4 Corrección de las primitivas numéricas (`con-numeros`, `dividir`, `resto`)

**Especificación.** Sean $a, b$ los valores de los operandos.

- **Aritmética** (`+`, `-`, `*`): si ambos son enteros, el resultado es el entero
  correspondiente; si ambos son flotantes, el flotante correspondiente; en otro
  caso, $\bot_{err}$ (no se mezclan tipos ni se aceptan valores no numéricos).
- **División `/`:** entre enteros, $\operatorname{quotient}(a, b)$ (división entera,
  truncada hacia cero), con $\bot_{err}$ si $b = 0$. Entre flotantes, $a / b$, con
  $\bot_{err}$ si $b = 0.0$.
- **Resto `%`:** solo entre enteros, $\operatorname{remainder}(a, b)$ (el signo es el del
  dividendo), con $\bot_{err}$ si $b = 0$. En otro caso, $\bot_{err}$.

**Código.**

```racket
(define con-numeros
  (lambda (nombre args f-ent f-flot)
    (begin
      (verificar-aridad nombre 2 args)
      (let ((a (car args)) (b (cadr args)))
        (cases valor a
          (int-val (x)
            (cases valor b
              (int-val (y) (f-ent x y))
              (else (error-numerico nombre a b))))
          (float-val (x)
            (cases valor b
              (float-val (y) (f-flot x y))
              (else (error-numerico nombre a b))))
          (else (error-numerico nombre a b)))))))

(define dividir
  (lambda (args)
    (con-numeros 'div args
      (lambda (x y) (if (= y 0)
                        (eopl:error 'div "division por cero")
                        (int-val (quotient x y))))
      (lambda (x y) (if (= y 0.0)
                        (eopl:error 'div "division por cero")
                        (float-val (/ x y)))))))
```

**Estrategia de demostración:** análisis por casos sobre el par de
constructores de $(a, b)$. Las funciones no son recursivas.

**Demostración.** Hay cuatro casos exhaustivos:

- $(\texttt{int}, \texttt{int})$: `con-numeros` aplica `f-ent`. Para `+`, `-`, `*` es la
  operación sobre enteros envuelta en `int-val`. Para `/`, si $y = 0$ da error de
  división por cero y, si no, $\operatorname{quotient}(x, y)$.
- $(\texttt{float}, \texttt{float})$: aplica `f-flot`; el caso de `/` compara con
  `0.0` (también cubre `-0.0`, porque `(= -0.0 0.0)` es verdadero).
- $(\texttt{int}, \texttt{float})$ o $(\texttt{float}, \texttt{int})$: el `else` del
  `cases` interior llama a `error-numerico`. No se convierte ningún valor
  implícitamente.
- Cualquier operando no numérico: el `else` exterior llama a `error-numerico`.

`resto` se demuestra igual con un `cases` anidado: solo `(int, int)` produce un
valor, y el divisor cero se rechaza antes de llamar a `remainder`.

**Terminación.** No hay recursión: cada función hace un número fijo de pasos.

**Conclusión:** las primitivas numéricas cumplen su especificación; la división
por cero se reporta con `eopl:error` en enteros y en flotantes.

---

### 2.5 Corrección de `reemplazar-nth`, `newref!`, `deref-ref` y `setref!` (almacén)

**Especificación.** Sea $\langle\sigma, \Theta\rangle$ el estado.

- `newref!(v)`: devuelve $\lvert\sigma\rvert$ y deja $\langle\sigma \cdot v, \Theta\rangle$ (la celda nueva va
  al final). Es un error si $v$ no es un valor del lenguaje.
- `deref-ref(ℓ)`: devuelve $\sigma(\ell)$ si $0 \le \ell < \lvert\sigma\rvert$, y $\bot_{err}$ si no.
- `setref!(ℓ, v)`: si $\ell$ es válida, deja $\langle\sigma[\ell \mapsto v], \Theta'\rangle$, donde
  $\Theta'$ anota el valor anterior en la transacción superior, si la hay y si es
  la primera escritura de esa transacción sobre una celda que ya existía al
  abrirla (ver `tx-anotar!` abajo). Si $\ell$ no es válida, $\bot_{err}$.

**Código** (`src/almacen.rkt`).

```racket
(define reemplazar-nth
  (lambda (lista n v)
    (if (= n 0)
        (cons v (cdr lista))
        (cons (car lista) (reemplazar-nth (cdr lista) (- n 1) v)))))

(define setref!
  (lambda (r v)
    (begin
      (verificar-inicializado 'setref!)
      (if (referencia-valida? r)
          (begin
            (tx-anotar! r)
            (escribir-celda! r v))
          (eopl:error 'setref! "referencia inválida: ~s" r)))))

(define tx-anotar!
  (lambda (r)
    (if (null? the-transacciones)
        #t
        (cases transaccion (car the-transacciones)
          (una-transaccion (tamano diario)
            (if (and (< r tamano) (not (tx-buscar r diario)))
                (set! the-transacciones
                      (cons (una-transaccion
                             tamano
                             (cons (cons r (list-ref the-store r)) diario))
                            (cdr the-transacciones)))
                #t))))))
```

**Lema E (escritura).** Para una lista $L$ y $0 \le n < \lvert L\rvert$,
`reemplazar-nth(L, n, v)` tiene longitud $\lvert L\rvert$, vale $v$ en la posición $n$ y
coincide con $L$ en las demás.

*Demostración.* Por inducción sobre $n$. Si $n = 0$, el resultado es
`(cons v (cdr L))`: longitud igual, $v$ en la posición 0, el resto es la cola de
$L$. Si $n > 0$, es `(cons (car L) (reemplazar-nth (cdr L) (n-1) v))`; como
$n - 1 < \lvert\texttt{cdr}\,L\rvert$, la hipótesis de inducción da el resultado sobre la
cola y la cabeza queda intacta. La medida $n$ decrece, y la condición
$n < \lvert L\rvert$ evita el `cdr` de la lista vacía (la garantiza
`referencia-valida?` antes de llamar). $\square$

**Demostración de las operaciones.**

- `newref!`: `append` agrega $v$ al final, así que la celda nueva tiene índice
  $\lvert\sigma\rvert$, que es lo que devuelve, y las demás celdas no cambian. La pila
  $\Theta$ no se toca.
- `deref-ref`: está definida por `list-ref` sobre un índice que
  `referencia-valida?` acaba de verificar ($0 \le \ell < \lvert\sigma\rvert$). Fuera de ese
  rango da `eopl:error`.
- `setref!`: por el Lema E, `escribir-celda!` produce $\sigma[\ell \mapsto v]$.
  `tx-anotar!` no toca $\sigma$; solo agrega $(\ell, \sigma(\ell))$ al diario de la
  transacción superior cuando $\ell < n$ y $\ell \notin \operatorname{dom}J$ (así el diario
  mantiene claves distintas, y menores que $n$). `tx-anotar!` ejecuta *antes*
  de escribir, así que lo anotado es el valor viejo.
- **Terminación.** `reemplazar-nth` recursa sobre $n$; `tx-buscar` recorre el
  diario, una lista finita que se acorta en cada paso.

**Propiedades que se deducen.**

- **Lecturas tentativas.** Si $\sigma' = \sigma[\ell \mapsto v]$, entonces
  $\texttt{deref-ref}(\ell)$ sobre $\sigma'$ devuelve $v$, también dentro de un bloque
  `atomic`: la lectura no mira el diario, mira el almacén. La reversión
  ocurre al final, no durante.
- **Aislamiento entre celdas.** $\sigma'(\ell') = \sigma(\ell')$ para todo
  $\ell' \ne \ell$.
- **Quién cambia la longitud.** `newref!` es la única operación que la
  aumenta; `revertir-transaccion!` es la única que la disminuye, y solo hasta
  el tamaño que había al entrar al bloque.

**Conclusión:** las operaciones del almacén cumplen su especificación.

---

### 2.6 Corrección de `tx-tomar`, `tx-restaurar!` y `revertir-transaccion!`

**Especificación.**

- `tx-tomar(L, n)` devuelve los primeros $n$ elementos de $L$ (si $n \le \lvert L\rvert$).
- `tx-restaurar!(J)`, con $J$ de claves distintas y menores que $\lvert\sigma\rvert$,
  deja $\sigma \lhd J$: la celda $\ell$ vale $J(\ell)$ si $\ell \in \operatorname{dom}J$ y
  $\sigma(\ell)$ en otro caso; la longitud no cambia.
- `revertir-transaccion!`, con $\Theta = \langle n, J\rangle \cdot \Theta'$, deja
  $\langle(\sigma \lhd J){\restriction}_n,\ \Theta'\rangle$. Es un error si $\Theta$ es vacía.

**Código.**

```racket
(define tx-restaurar!
  (lambda (diario)
    (if (null? diario)
        #t
        (begin
          (escribir-celda! (car (car diario)) (cdr (car diario)))
          (tx-restaurar! (cdr diario))))))

(define tx-tomar
  (lambda (lista n)
    (if (= n 0)
        '()
        (cons (car lista) (tx-tomar (cdr lista) (- n 1))))))

(define revertir-transaccion!
  (lambda ()
    (if (null? the-transacciones)
        (eopl:error 'revertir-transaccion! "no hay transacción abierta")
        (cases transaccion (car the-transacciones)
          (una-transaccion (tamano diario)
            (begin
              (tx-restaurar! diario)
              (set! the-store (tx-tomar the-store tamano))
              (set! the-transacciones (cdr the-transacciones))))))))
```

**Demostración.**

- **`tx-tomar`**, por inducción sobre $n$. Si $n = 0$, devuelve `'()`, que son los
  0 primeros elementos. Si $n > 0$, devuelve la cabeza de la lista seguida de los $n-1$ primeros
  elementos de la cola, que por hipótesis de inducción son los siguientes
  $n-1$ elementos de $L$. La medida $n$ decrece y la pre-condición $n \le \lvert L\rvert$
  asegura que `car`/`cdr` nunca se aplican a la lista vacía.
- **`tx-restaurar!`**, por inducción sobre $\lvert J\rvert$. Si $J$ es vacío no hace
  nada, y $\sigma \lhd [] = \sigma$. Si $J = (\ell, v) :: J'$, escribe $v$ en la
  celda $\ell$ y sigue con $J'$. Como las claves de $J$ son distintas, ninguna de
  las escrituras posteriores pisa a $\ell$, de modo que el orden no importa y el
  resultado es $\sigma \lhd J$ (Lema E en cada escritura). La medida $\lvert J\rvert$ decrece.
  *Observación:* el enunciado pide restaurar "en orden inverso al de las
  escrituras". Como el diario guarda una sola entrada por celda (la de la
  primera escritura), el orden no afecta el resultado y esa condición se
  cumple.
- **`revertir-transaccion!`**: compone las dos anteriores y saca la transacción
  superior de la pila. Las claves de $J$ son menores que $n \le \lvert\sigma\rvert$ (ver
  la invariante de bien formación, 3.1), de modo que `tx-restaurar!` está dentro
  de su pre-condición, y `tx-tomar` también ($n \le \lvert\sigma\rvert$).

**Conclusión:** `revertir-transaccion!` deja $\langle(\sigma \lhd J){\restriction}_n,\ \Theta'\rangle$.
Las dos funciones auxiliares terminan por la medida indicada.

---

### 2.7 Corrección de `tx-fusionar` y `confirmar-transaccion!`

**Especificación.** Sea $\Theta = \langle n, J\rangle \cdot \Theta'$.

- `confirmar-transaccion!` deja el almacén $\sigma$ intacto y saca la transacción
  superior. Si $\Theta' = []$, el diario se descarta. Si
  $\Theta' = \langle n', J'\rangle \cdot \Theta''$, la transacción padre pasa a ser
  $\langle n', \mathrm{merge}(J, J', n')\rangle$, donde

$$
\mathrm{merge}(J, J', n') = J' \cup \{(\ell, v) \in J \mid \ell < n' \,\land\, \ell \notin \operatorname{dom}J'\}
$$

  Es un error si $\Theta$ es vacía.

**Código.**

```racket
(define tx-fusionar
  (lambda (diario-h diario-p tam-p)
    (cond ((null? diario-h) diario-p)
          ((and (< (car (car diario-h)) tam-p)
                (not (tx-buscar (car (car diario-h)) diario-p)))
           (tx-fusionar (cdr diario-h) (cons (car diario-h) diario-p) tam-p))
          (else (tx-fusionar (cdr diario-h) diario-p tam-p)))))

(define confirmar-transaccion!
  (lambda ()
    (if (null? the-transacciones)
        (eopl:error 'confirmar-transaccion! "no hay transacción abierta")
        (cases transaccion (car the-transacciones)
          (una-transaccion (tamano diario)
            (begin
              (set! the-transacciones (cdr the-transacciones))
              (tx-pasar-al-padre! diario)))))))
```

**Lema F (fusión).** `tx-fusionar(J, J', n')` devuelve una lista cuyas entradas son
las de $J'$ más las entradas $(\ell, v)$ de $J$ con $\ell < n'$ y $\ell$ no presente
en $J'$ (ni en las ya agregadas). Si $J'$ tiene claves distintas, el resultado
también.

*Demostración.* Por inducción sobre $\lvert J\rvert$, con $J'$ como acumulador. Si
$J = []$, devuelve $J'$. Si la primera entrada $(\ell, v)$ cumple $\ell < n'$ y
$\ell \notin \operatorname{dom}J'$, la agrega al acumulador y sigue con el resto; como $\ell$ no estaba en
el acumulador, sus claves siguen siendo distintas. En otro caso la descarta.
Por hipótesis de inducción el resto se fusiona del mismo modo. Cada llamada
recursiva recibe la cola de $J$: la medida $\lvert J\rvert$ decrece. $\square$

**Demostración de `confirmar-transaccion!`.** Quita la transacción superior (el
`set!` ocurre antes de `tx-pasar-al-padre!`, de modo que esa función ve a la
transacción padre como superior). Si la pila quedó vacía, no hay padre y
`tx-pasar-al-padre!` no hace nada. Si hay padre $\langle n', J'\rangle$, la sustituye por
$\langle n', \texttt{tx-fusionar}(J, J', n')\rangle$, que por el Lema F es
$\langle n', \mathrm{merge}(J, J', n')\rangle$. El almacén no se toca. $\square$

**Conclusión:** `confirmar-transaccion!` cumple su especificación. La fusión
es la que permite que un aborto *posterior* del padre también deshaga las
escrituras que una hija ya confirmó (ver 3.2).

---

### 2.8 Corrección de `evaluar-atomic` y `evaluar-abort`

**Código.**

```racket
(define evaluar-abort
  (lambda (e amb)
    (let ((msg (valor->string (value-of e amb))))
      (if (transaccion-activa?)
          (raise (list 'aborto-txlang msg))
          (eopl:error 'abort "abort fuera de un bloque atomic: ~s" msg)))))

(define evaluar-atomic
  (lambda (cuerpo id manejador amb)
    (begin
      (abrir-transaccion!)
      (let ((r (with-handlers ((tx-aborto? (lambda (e) e)))
                 (let ((v (value-of cuerpo amb)))
                   (begin
                     (confirmar-transaccion!)
                     v)))))
        (if (valor? r)
            r
            (begin
              (revertir-transaccion!)
              (value-of manejador
                        (extend-env (list id)
                                    (list (str-val (tx-mensaje r)))
                                    amb))))))))
```

**Notación de la evaluación.** Se escribe $\llbracket e \rrbracket\rho : \langle\sigma,\Theta\rangle \Downarrow \langle v, \sigma', \Theta'\rangle$
cuando la evaluación termina con valor $v$, y
$\langle\sigma,\Theta\rangle \Uparrow \langle m, \sigma', \Theta'\rangle$ cuando termina con un aborto de
mensaje $m$ que no atrapó nadie dentro de $e$. $\lvert\Theta\rvert$ es la altura de la pila.

**Lema D (disciplina de pila).** Si la evaluación de $e$ termina y no hay ningún
`eopl:error`, entonces $\lvert\Theta'\rvert = \lvert\Theta\rvert$, tanto si termina con valor como con
aborto. Además, un aborto solo se produce con $\lvert\Theta\rvert > 0$ y siempre lo atrapa el
bloque `atomic` más interno que esté evaluando su cuerpo.

*Demostración.* Por inducción sobre la evaluación. Los constructores que no son
`atomic` ni `abort` (`let`, `begin`, `if`, `while`, `apply`, primitivas,
`ref`, `set`, `new`, `field`...) componen subevaluaciones: por hipótesis de
inducción cada una conserva la altura, y si alguna aborta, la excepción se
propaga sin tocar la pila. Casos propios:

- `abort(E)`: evalúa $E$ (la altura se conserva por hipótesis de inducción) y
  levanta la excepción solo si `transaccion-activa?`, es decir, si
  $\lvert\Theta\rvert > 0$; con la pila vacía, es un `eopl:error`, no un aborto. Por tanto
  un aborto solo ocurre con $\lvert\Theta\rvert > 0$.
- `atomic`: abre una transacción (altura $h + 1$). El cuerpo termina, por
  hipótesis de inducción, a altura $h + 1$. Si devuelve un valor, `confirmar`
  vuelve a $h$ y devuelve el valor. Si aborta, el `with-handlers` atrapa la
  excepción, `revertir` vuelve a $h$ y el manejador se evalúa a altura $h$; por
  hipótesis de inducción termina a altura $h$, con valor o con un aborto.
  Ese último aborto está *fuera* del `with-handlers` de este bloque, y por
  eso lo atrapa un bloque exterior (el padre).
- **Quién atrapa.** Con $\lvert\Theta\rvert > 0$ hay al menos un `atomic` cuyo cuerpo está en
  evaluación (las transacciones solo las abre `evaluar-atomic` y las cierra
  antes de evaluar el manejador). La excepción sube por la pila de
  llamadas de Racket hasta el primer `with-handlers` con predicado
  `tx-aborto?`, que es el del `atomic` más interno en curso. Esto vale aunque
  el `abort` esté dentro de un procedimiento llamado desde el bloque: el
  aborto sigue la pila dinámica de llamadas, no el alcance léxico. $\square$

**Especificación de `evaluar-atomic`.** Sea $\langle\sigma_0, \Theta_0\rangle$ el estado
de entrada y $\rho$ el ambiente.

1. Si el cuerpo termina con valor $v$, el bloque vale $v$ y las escrituras del
   cuerpo quedan en el almacén; la transacción se confirma (si hay padre, le
   pasa su diario).
2. Si el cuerpo aborta con mensaje $m$, el estado pasa a ser exactamente
   $\langle\sigma_0, \Theta_0\rangle$ (Teorema de la sección 3.2) y el bloque vale lo que
   valga el manejador evaluado en $\rho[id \mapsto \texttt{str-val}(m)]$, ya fuera de la
   transacción.

**Demostración.** Por el Lema D, entre `abrir-transaccion!` y el punto de salida
las operaciones del almacén forman un *bloque bien anidado* (cada `atomic`
interior termina con `confirmar` o con `revertir`). En el caso 1, la
transacción abierta es la superior justo antes del `confirmar`, así que éste
la saca y la fusiona con el padre (2.7). En el caso 2, el predicado `(valor? r)`
distingue el aborto (una lista, que no es un `valor`) de un resultado normal;
`revertir-transaccion!` aplica el Teorema 1 de la sección 3.2, y el manejador se
evalúa en `extend-env` con el mensaje como cadena y con el ambiente $\rho$ de
entrada. El manejador no está protegido por el `with-handlers` de este bloque,
de manera que su aborto lo atrapa el padre. $\square$

**Terminación.** `evaluar-atomic` termina si terminan el cuerpo y el manejador.
`abort` fuera de todo `atomic` detiene el programa con error, como pide el enunciado.

**Conclusión:** `evaluar-atomic` y `evaluar-abort` cumplen la semántica de
apertura, confirmación, aborto y anidamiento del enunciado.

---

### 2.9 Corrección de `reg-validar-campos` (registros)

**Especificación.**

- **Tipo:** `reg-validar-campos : símbolo × lista(símbolo) -> lista((símbolo . tipo))`
- **Pre-condición:** el registro `nombre` fue declarado con `record`.
- **Post-condición:** devuelve las declaraciones del registro si la lista de
  campos dada $ids$ cumple las tres condiciones a la vez: (a) no tiene campos
  repetidos, (b) no tiene campos que el registro no declare, (c) no le falta
  ninguno de los declarados. Si falla alguna, $\bot_{err}$ con un mensaje que
  nombra el campo y el registro.

**Código.**

```racket
(define reg-sin-sobrantes
  (lambda (nombre declarados ids)
    (cond ((null? ids) #t)
          ((reg-miembro? (car ids) declarados)
           (reg-sin-sobrantes nombre declarados (cdr ids)))
          (else (eopl:error 'new "el registro ~s no declara el campo ~s"
                            nombre (car ids))))))

(define reg-validar-campos
  (lambda (nombre ids)
    (let ((decl (campos-de-registro nombre)))
      (begin
        (reg-sin-repetidos nombre ids)
        (reg-sin-sobrantes nombre (map car decl) ids)
        (reg-sin-faltantes nombre (map car decl) ids)
        decl))))
```

**Estrategia de demostración:** inducción sobre la longitud de la lista que
recorre cada auxiliar.

**Demostración.**

- `reg-sin-sobrantes`: si $ids = []$ devuelve `#t` (ningún sobrante). Si la
  cabeza está declarada, la respuesta es la de la cola (hipótesis de
  inducción); si no, error con ese campo. Luego devuelve `#t` si y solo si todo
  campo dado está declarado.
- `reg-sin-repetidos` es análoga: la cabeza no puede estar en la cola.
- `reg-sin-faltantes` recorre los campos *declarados* y exige que cada uno
  esté en $ids$: es el caso simétrico.
- `reg-validar-campos` ejecuta las tres en secuencia; llega a devolver `decl`
  si y solo si ninguna levantó error, es decir, si (a), (b) y (c) valen. Con
  (a), (b) y (c), el conjunto de campos dados es exactamente el declarado, sin
  repetidos, que es la condición del enunciado (en cualquier orden, todos
  presentes, ninguno sobrante).
- **Terminación.** Cada auxiliar recorre una lista finita que se acorta en cada
  llamada recursiva.

**Conclusión:** `reg-validar-campos` acepta exactamente las construcciones `new`
válidas y rechaza con un mensaje claro las que tienen un campo repetido, sobrante o faltante.

---

### 2.10 Corrección de `tipo=?` y `unir-tipos` (chequeador)

**Especificación.**

- `tipo=?(a, b)` es verdadera si y solo si $a$ y $b$ son estructuralmente
  iguales (mismos constructores, en `ref-tipo` y `proc-tipo` con componentes
  iguales; en `registro-tipo`, el mismo nombre).
- `unir-tipos(donde, a, b)`: el tipo comodín $\star$ (el de `abort`) se une con
  cualquier tipo y da ese tipo; dos tipos concretos se unen si y solo si son
  iguales, y dan ese tipo; en otro caso, error "se esperaba $a$ y se encontró $b$".

**Código.**

```racket
(define unir-tipos
  (lambda (donde a b)
    (cond ((cualquiera? a) b)
          ((cualquiera? b) a)
          ((tipo=? a b) a)
          (else (error-de-tipo donde a b)))))
```

**Demostración.**

- `tipo=?`, por inducción sobre el tamaño de $a$ (número de nodos del tipo).
  Para los constructores sin campos, es verdadera exactamente cuando $b$ tiene el
  mismo constructor. Para `ref-tipo(x)`, exige que $b$ sea `ref-tipo(y)` y que
  `tipo=?(x, y)` valga, que es verdadero por hipótesis de inducción si y solo si
  son iguales. Para `proc-tipo`, compara los parámetros uno a uno con
  `lista-tipos=?` (inducción sobre la longitud de la lista) y los retornos. La
  medida (tamaño de $a$) decrece en cada llamada.
- `unir-tipos` se demuestra por casos: es una cadena de condiciones
  exhaustiva. La relación es simétrica e idempotente, y $\star$ es neutro.

**Conclusión:** `tipo=?` es la igualdad estructural y `unir-tipos` implementa
la unión de ramas que usan `if`, `atomic` y las primitivas.

---

### 2.11 Corrección de `unparse` (ida y vuelta)

**Especificación.**

- **Tipo:** `unparse : programa -> string`
- **Post-condición:** para todo árbol $t$ producido por `scan&parse`,
  $\texttt{scan\&parse}(\texttt{unparse}(t)) = t$.

**Estrategia de demostración:** inducción estructural sobre $t$ (programa,
declaración, tipo, expresión, primitiva).

**Demostración.** Cada cláusula de `unparse-expresion` escribe la producción
concreta de la gramática con sus palabras reservadas y separadores, y las
subexpresiones recursivamente:

- **Casos base.** Literales: `lit-exp` y `flotante-exp` escriben el número con
  `number->string`, que da el mismo token que el scanner leyó (incluido el
  signo `-`, parte del token); `cadena-exp` y `caracter-exp` conservan sus
  comillas en el árbol y se escriben tal cual; `true`, `false`, `unit` y los
  identificadores son sus propias palabras.
- **Caso inductivo.** Para `let`, `begin`, `if`, `while`, `proc`, `apply`,
  `letrec`, `atomic`, `abort`, `new`, `field`, `ref`, `deref`, `set` y las
  primitivas, el texto es la producción con los textos de los hijos puestos en
  sus lugares. Por hipótesis de inducción cada hijo, al volver a parsearse,
  da el mismo hijo. Las listas se separan con la misma coma o punto y coma que
  usa la gramática (`unir` con `", "` o `"; "`), y las repeticiones sin
  separador (`elif`, funciones de `letrec`, declaraciones `record`) se
  separan con espacio o salto de línea, que el scanner descarta. Como la
  gramática tiene un único árbol de derivación para cada texto, el parser
  recupera $t$.
- **Terminación.** Cada llamada recursiva es sobre un hijo del árbol: la
  altura decrece.

**Límites.** Los comentarios no están en el árbol, por lo que no sobreviven al
ida y vuelta (el árbol sí). Los flotantes con exponente que Racket escribe como
`1e21` no coinciden con el token `flotante` de la especificación léxica, y por
eso no se garantiza la propiedad para ellos. Las pruebas `ida-y-vuelta` de
`pruebas-txlang.rkt` verifican la propiedad sobre los ejemplos del anexo.

**Conclusión:** `unparse` es correcta respecto a su especificación para los
programas del lenguaje, con las salvedades indicadas.

---

## 3. Propiedades adicionales

### 3.1 Bien formación del estado del almacén

Se dice que $\langle\sigma, \Theta\rangle$ está **bien formado** si cada transacción
$\langle n_i, J_i\rangle$ de $\Theta = \tau_1 \cdot \tau_2 \cdots \tau_k$ (de la superior a la
inferior) cumple:

- **(W1)** $n_i \le \lvert\sigma\rvert$;
- **(W2)** las claves de $J_i$ son distintas y todas menores que $n_i$;
- **(W3)** $n_1 \ge n_2 \ge \cdots \ge n_k$ (las superiores se abrieron después y
  con un almacén al menos tan grande).

**Proposición 1.** El estado inicial $\langle [], [] \rangle$ está bien formado y cada
operación del almacén (`newref!`, `setref!`, `abrir`, `confirmar`, `revertir`)
lo preserva.

*Demostración.* Por casos sobre la operación.

- Estado inicial: $\Theta$ vacía, W1 a W3 valen sin condiciones.
- `newref!`: $\lvert\sigma\rvert$ crece, así que W1 se mantiene; $\Theta$ no cambia.
- `setref!`: $\lvert\sigma\rvert$ no cambia. El diario de la transacción superior solo
  gana una clave $\ell < n$ que no estaba, así que W2 se mantiene.
- `abrir`: agrega $\langle\lvert\sigma\rvert, \varnothing\rangle$ al tope. W1 vale con igualdad; W2
  trivialmente; W3 porque $\lvert\sigma\rvert \ge n_i$ para todos los $i$ por W1.
- `confirmar`: saca el tope. W1 y W3 se conservan al quitar un elemento. En el
  padre, $\mathrm{merge}$ solo agrega claves $< n'$ que no estaban (Lema F), así que
  W2 se mantiene.
- `revertir`: saca el tope $\langle n, J\rangle$ y deja el almacén en longitud $n$.
  Las transacciones restantes tienen $n_i \le n$ por W3, así que W1 y W3
  siguen valiendo. $\square$

### 3.2 Invariante de la transacción

**Definiciones.** Un **bloque bien anidado** es una secuencia de acciones
`abrir; A1 … Ak; fin`, donde `fin` es `confirmar` o `revertir` y cada $A_i$ es
`newref!(v)`, `setref!(ℓ, v)` (las lecturas `deref` no cambian el estado) o un
bloque bien anidado. Es lo que produce un `atomic` por el Lema D de 2.8.

Para una transacción $\tau = \langle n, J\rangle$ que está en la pila, y un
almacén de referencia $\sigma_{ref}$ (el que había al abrirla), se define la
**consistencia**

$$
\mathrm{Cons}(\sigma, \tau, \sigma_{ref}) \;\equiv\; n = \lvert\sigma_{ref}\rvert \le \lvert\sigma\rvert \;\land\; \forall \ell < n :\;
\begin{cases}
J(\ell) = \sigma_{ref}(\ell) & \text{si } \ell \in \operatorname{dom}J\\
\sigma(\ell) = \sigma_{ref}(\ell) & \text{si } \ell \notin \operatorname{dom}J
\end{cases}
$$

Es decir: toda celda anterior a la apertura, o bien está anotada en el diario
con su valor original, o bien todavía vale su valor original.

**Teorema 1 (reversión).** Sea $\langle\sigma_0, \Theta_0\rangle$ un estado bien formado y
`B = abrir; A1 … Ak; revertir` un bloque bien anidado ejecutado desde él. El
estado final es exactamente $\langle\sigma_0, \Theta_0\rangle$.

**Teorema 2 (confirmación consistente).** Sea
`B = abrir; A1 … Ak; confirmar` ejecutado desde $\langle\sigma_0, \Theta_0\rangle$ bien
formado, con $\Theta_0 = \langle n', J'\rangle \cdot \Theta''$ y
$\mathrm{Cons}(\sigma_0, \langle n', J'\rangle, \sigma_{ref}')$. Entonces, en el estado final
$\langle\sigma_k, \langle n', J'' \rangle \cdot \Theta''\rangle$, vale
$\mathrm{Cons}(\sigma_k, \langle n', J''\rangle, \sigma_{ref}')$: la transacción padre sigue siendo
consistente tras la confirmación de la hija.

**Lema A (acciones elementales).** Sea $\tau = \langle n, J\rangle$ la transacción superior
con $\mathrm{Cons}(\sigma, \tau, \sigma_{ref})$. Después de `newref!(v)` o de
`setref!(ℓ, v)` vale $\mathrm{Cons}(\sigma', \tau', \sigma_{ref})$, donde $\tau'$ es la
transacción superior resultante. Las transacciones inferiores no cambian.

*Demostración.*

- `newref!(v)`: $\lvert\sigma\rvert$ crece (así $n \le \lvert\sigma'\rvert$) y las celdas $\ell < n$
  no cambian, de modo que las dos condiciones valen igual que antes.
- `setref!(ℓ, v)` con $\ell \ge n$: no cambia ninguna celda $< n$ ni el diario.
- `setref!(ℓ, v)` con $\ell < n$ y $\ell \in \operatorname{dom}J$: el diario no cambia, y la
  condición para $\ell$ es $J(\ell) = \sigma_{ref}(\ell)$, que no depende del
  almacén actual. Las demás celdas no cambian.
- `setref!(ℓ, v)` con $\ell < n$ y $\ell \notin \operatorname{dom}J$: por la segunda condición
  de $\mathrm{Cons}$, $\sigma(\ell) = \sigma_{ref}(\ell)$. `tx-anotar!` agrega
  $(\ell, \sigma(\ell))$ al diario, esto es $(\ell, \sigma_{ref}(\ell))$, así que la
  primera condición vale para $\ell$ en el diario nuevo. Las demás celdas no
  cambian. $\square$

**Lema B (bloques interiores).** Sea $\tau = \langle n, J\rangle$ la transacción superior
con $\mathrm{Cons}(\sigma, \tau, \sigma_{ref})$, y sea $G$ un bloque bien anidado
ejecutado con $\tau$ debajo de la transacción que abre. Al terminar $G$, la
transacción superior $\tau'$ cumple $\mathrm{Cons}(\sigma', \tau', \sigma_{ref})$ y las
transacciones inferiores a $\tau$ no cambiaron.

*Demostración.* Por inducción sobre el número de acciones de $G$ (incluidas las
de los bloques que contiene). Sea $\gamma = \langle m, K\rangle$ la transacción que
abre $G$, con $m = \lvert\sigma\rvert \ge n$ (por la parte $n \le \lvert\sigma\rvert$ de $\mathrm{Cons}$).
Mientras $\gamma$ esté en la pila, las acciones solo cambian $\gamma$ (Lema A) o
bloques más interiores, y $\tau$ no se toca. Al terminar $G$:

- **`fin` = `revertir`.** Por el Teorema 1 aplicado a $G$ (que tiene menos acciones
  que $B$, así que vale por la hipótesis de inducción), el estado vuelve a ser
  exactamente el anterior a abrir $G$. Como entonces valía
  $\mathrm{Cons}(\sigma, \tau, \sigma_{ref})$, sigue valiendo.
- **`fin` = `confirmar`.** Sea $\sigma_G$ el almacén al abrir $G$ y $\sigma'$ el
  actual. Por el Lema A y la hipótesis de inducción, vale
  $\mathrm{Cons}(\sigma', \gamma, \sigma_G)$. El diario nuevo del padre es
  $J^* = \mathrm{merge}(K, J, n)$ (2.7). Se verifica
  $\mathrm{Cons}(\sigma', \langle n, J^*\rangle, \sigma_{ref})$ para toda $\ell < n$:
  1. Si $\ell \in \operatorname{dom}J$: $J^*(\ell) = J(\ell) = \sigma_{ref}(\ell)$, por
     $\mathrm{Cons}(\sigma, \tau, \sigma_{ref})$.
  2. Si $\ell \in \operatorname{dom}J^* \setminus \operatorname{dom}J$: entonces $\ell \in \operatorname{dom}K$ y
     $J^*(\ell) = K(\ell) = \sigma_G(\ell)$ (por $\mathrm{Cons}$ de $\gamma$, pues $\ell < n \le m$). Como
     $\ell \notin \operatorname{dom}J$, $\sigma_G(\ell) = \sigma_{ref}(\ell)$ (por el $\mathrm{Cons}$
     de $\tau$ en el momento de abrir $G$), luego $J^*(\ell) = \sigma_{ref}(\ell)$.
  3. Si $\ell \notin \operatorname{dom}J^*$: entonces $\ell \notin \operatorname{dom}J$ y $\ell \notin \operatorname{dom}K$. Por
     $\mathrm{Cons}$ de $\gamma$, $\sigma'(\ell) = \sigma_G(\ell)$, y por el de $\tau$,
     $\sigma_G(\ell) = \sigma_{ref}(\ell)$.

  Además $n \le \lvert\sigma'\rvert$: $\lvert\sigma\rvert$ solo crece con `newref!` o baja con un
  `revertir` interior, y este último deja $\lvert\sigma\rvert = m' \ge n$ por W3.
  Los marcos inferiores a $\tau$ no cambian: el `confirmar` modifica solo el
  inmediato inferior a $\gamma$, que es $\tau$. $\square$

**Demostración del Teorema 1.** Por inducción fuerte sobre el número total de
acciones de `B` (el Lema B usa el Teorema 1 para bloques interiores, que tienen
menos acciones). Sea $F = \langle n_0, \varnothing\rangle$ con
$n_0 = \lvert\sigma_0\rvert$ la transacción que abre `B`. Al abrir, vale
$\mathrm{Cons}(\sigma_0, F, \sigma_0)$: $n_0 = \lvert\sigma_0\rvert$ y el diario está vacío, de modo
que la segunda condición es $\sigma_0(\ell) = \sigma_0(\ell)$. Cada acción $A_i$
es elemental (Lema A) o un bloque interior (Lema B), así que
$\mathrm{Cons}(\sigma, F_i, \sigma_0)$ se mantiene hasta antes del `revertir`, con
$F_i = \langle n_0, J\rangle$ la transacción superior en ese momento. Ahora,
`revertir` deja el almacén $(\sigma \lhd J){\restriction}_{n_0}$ (2.6). Para $\ell < n_0$:

- si $\ell \in \operatorname{dom}J$, la celda vale $J(\ell) = \sigma_0(\ell)$;
- si $\ell \notin \operatorname{dom}J$, la celda vale $\sigma(\ell) = \sigma_0(\ell)$.

El almacén tiene longitud $n_0 = \lvert\sigma_0\rvert$: por tanto es $\sigma_0$. Las
transacciones inferiores no cambiaron (Lema B y 3.1), y `revertir` solo saca
$F$ de la pila: la pila es $\Theta_0$. $\square$

**Demostración del Teorema 2.** Es el caso `confirmar` del Lema B con $G = B$ y
$\tau = \langle n', J'\rangle$. $\square$

**Corolarios.**

- **Celdas creadas dentro.** Las celdas con índice $\ge \lvert\sigma_0\rvert$ desaparecen
  al revertir, porque el almacén se recorta a $\lvert\sigma_0\rvert$, y `tx-anotar!` nunca
  las anotó (la condición $\ell < n$).
- **Transacción hija que confirmó antes de que el padre abortara.** Es el caso
  `confirmar` del Lema B: el diario de la hija se fusiona en el del padre
  (sin pisar lo que el padre ya había anotado) y el Teorema 1, aplicado al
  padre, lo deshace todo. El ejemplo `hija confirmada y padre revierte` de
  las pruebas lo ejercita.
- **El aborto de la hija revierte solo lo suyo.** Por el Teorema 1 aplicado a
  la hija, el estado vuelve al que había al abrirla, en el que las escrituras
  previas del padre ya estaban hechas (ejemplo 4 del anexo).
- **Referencias descartadas.** Las celdas creadas dentro de un bloque que
  aborta solo se alcanzan, durante el bloque, desde el almacén, desde el
  ambiente del cuerpo o desde los valores intermedios. Al abortar, el
  almacén vuelve a $\sigma_0$, el manejador se evalúa en el ambiente de entrada y
  recibe solo una cadena. Ningún valor que sobreviva contiene una referencia
  a una celda descartada.

**Ejemplo numérico** (ejemplo 3 del anexo). $\sigma_0 = [100]$, la transacción
es $\langle 1, \varnothing\rangle$. `set saldo := -(deref(saldo), 150)` escribe la celda
0: el diario pasa a $\{(0, 100)\}$ y $\sigma = [-50]$. Dentro del bloque
`deref(saldo)` vale $-50$. `abort` revierte: $\sigma \lhd J = [100]$ y se
recorta a longitud 1, o sea $\sigma_0$.

**Conclusión:** el almacén queda idéntico al de la entrada del bloque al
revertir, también con anidamiento, y las lecturas dentro del bloque ven lo
tentativo.

### 3.3 Paso por referencia frente a paso por valor

En TxLang-UV todos los argumentos se pasan **por valor**: `aplicar-proc` liga cada
parámetro al valor del argumento (`extend-env ids args amb-clausura`). Lo que se
obtiene es paso por referencia porque una *referencia es un valor*.

**Proposición 2.** Sea `apply f (c)` con $c$ ligada a `ref-val(ℓ)` y
`f = proc (r: ref(int)) set r := e end`. Tras la llamada, $\sigma'(\ell) = v$, donde
$v$ es el valor de $e$, y `deref(c)` observa $v$ fuera del procedimiento.

*Demostración.* `aplicar-proc` liga `r` a `ref-val(ℓ)`: el mismo valor, no una
copia de $\sigma(\ell)$. `set r := e` evalúa `r` a `ref-val(ℓ)` y escribe $v$ en la
celda $\ell$ (2.5). La celda es la misma que ve el llamador por `c`, y `deref(c)`
lee el almacén (2.5). $\square$

**Contraste.**

- **Mismo programa, por valor.** Con `f = proc (x: int) ... end` y `apply f (deref(celda))`,
  el parámetro es una copia del entero: no existe ninguna celda que el
  procedimiento pueda escribir, y el llamador no observa cambios. El ejemplo 7
  del anexo (`duplicar`) funciona exactamente porque se pasa la celda.
- **Paso por referencia de EOPL (sección 4.5).** En el lenguaje con paso por
  referencia de EOPL, el parámetro formal se liga a la *referencia de la
  variable* del llamador y una asignación al parámetro (`set x = ...`) cambia la
  variable del llamador, sin que el programa lo diga en la llamada. En TxLang-UV
  eso no se da: el identificador no se reasigna nunca, y quien quiera que un
  procedimiento escriba debe pasar una `ref(T)` y escribir con `set` de forma
  explícita. El efecto se ve en el tipo del parámetro, `ref(int)`, y en la llamada.
- **Ventaja.** La posibilidad de efectos aparece en los tipos. Un procedimiento
  que recibe un `int` no puede alterar nada del llamador.

### 3.4 El ambiente liga valores, no referencias

**Decisión.** En TxLang-UV los valores expresados y los denotados son los
mismos (sección 2.6 del enunciado): el ambiente liga identificadores a valores
(`apply-env` devuelve un valor) y la mutación pasa por `ref-val`, que contiene
un índice del almacén.

**Contraste con EOPL.** El lenguaje `EXPLICIT-REFS` de EOPL (sección 4.2) hace lo
mismo que TxLang-UV: las referencias son valores (`ref-val`) con `newref`,
`deref` y `setref`, y el ambiente liga identificadores a valores. En
`IMPLICIT-REFS` (EOPL, sección 4.3) el ambiente liga *cada variable a una
referencia*, y `set x = e` reasigna el identificador: toda variable es una celda
y la lectura de una variable hace un `deref` implícito.

| Aspecto | TxLang-UV (referencias explícitas) | EOPL, referencias implícitas |
|---|---|---|
| Qué liga el ambiente | identificador a valor | identificador a referencia |
| Reasignar un identificador | no existe | `set x = e` |
| Dónde se ve la mutación | en los tipos (`ref(T)`) y en `deref`/`set` | en cada variable, sin marca |
| Compartir una celda | pasar la referencia como valor | pasar la variable (por referencia) |
| Transacciones | el almacén es la única fuente de mutación, y el diario la cubre | también, pero cada variable es mutable |

**Por qué conviene aquí.** La reversión de una transacción solo debe cubrir el
almacén: como el ambiente es inmutable, el diario de la sección 3.2 es completo.
Si los identificadores se pudieran reasignar, habría que registrar también las
ligaduras del ambiente.

**Representación del ambiente.** Se usa una representación con estructuras de
datos (`define-datatype`) y tres variantes: vacío, extendido y recursivo. La
alternativa de EOPL (sección 2.2) es la representación procedimental, en la
que el ambiente es una función; la elegida facilita imprimir y probar la
cadena de ambientes (ver el informe de AST, sección 3) y comparte la
interfaz (`empty-env`, `extend-env`, `apply-env`).

### 3.5 Ambientes recursivos de `letrec`

**Proposición 3.** Sea $\rho_r = \texttt{rec}(nombres, params, cuerpos, \rho)$. Para
cada función $f_i$ de `nombres` y cada llamada a ella con argumentos
$args$, el cuerpo se evalúa en $\rho_r' = \texttt{ext}(params_i, args, \rho_r)$ y en $\rho_r'$ todo
$f_j$ que no esté sombreado por un parámetro se resuelve de nuevo a una
clausura sobre $\rho_r$.

*Demostración.* Por 2.1, $\texttt{apply-env}(\rho_r, f_i) = \texttt{proc-val}(params_i, cuerpos_i, \rho_r)$.
`aplicar-proc` evalúa `cuerpos_i` en `extend-env(params_i, args, \rho_r)` $= \rho_r'$.
Para un $f_j$ del cuerpo, si $f_j \notin params_i$, el Corolario (sombra) de 2.1
dice que la búsqueda cae en $\rho_r$ y entrega `proc-val(params_j, cuerpos_j, \rho_r)`;
si $f_j \in params_i$, la ligadura del parámetro tiene prioridad (sombra). $\square$

Esto da la **recursión directa** ($i = j$) y la **mutua** ($i \ne j$, como `even` y
`odd`) con un solo mecanismo. La clausura se arma al buscar el nombre, de modo
que el ambiente nunca es cíclico (ver 2.1): es la misma idea de
`extend-env-rec` de EOPL (sección 3.4).

### 3.6 Reglas de tipo

Notación: $\Gamma$ es el ambiente de tipos (`ambiente-tipos`), que liga
identificadores a tipos y **no consulta el almacén**. $\star$ es el tipo comodín
de `abort`. Se escribe $t \simeq t'$ (*compatibles*) si $t = t'$ o alguno es $\star$
(`tipo-compatible?`), y $t \sqcup t'$ para la unión de `unir-tipos` (2.10).

**Literales y variables.**

$$
\dfrac{}{\Gamma \vdash n : \texttt{int}}
\qquad
\dfrac{}{\Gamma \vdash x : \texttt{float}}\ (x\ \text{flotante})
\qquad
\dfrac{}{\Gamma \vdash s : \texttt{string}}
\qquad
\dfrac{}{\Gamma \vdash c : \texttt{char}}
$$

$$
\dfrac{}{\Gamma \vdash \texttt{true},\texttt{false} : \texttt{bool}}
\qquad
\dfrac{}{\Gamma \vdash \texttt{unit} : \texttt{unit}}
\qquad
\dfrac{\Gamma(x) = t}{\Gamma \vdash x : t}
$$

**`let` y `begin`.** Las ligaduras se tipan en $\Gamma$, no en el ambiente
extendido, igual que se evalúan en el ambiente exterior.

$$
\dfrac{\Gamma \vdash e_i : t_i \quad \Gamma[x_1{:}t_1,\dots,x_n{:}t_n] \vdash b : t}
{\Gamma \vdash \texttt{let}\ x_i = e_i\ \texttt{in}\ b : t}
\qquad
\dfrac{\Gamma \vdash e_1 : t_1 \cdots \Gamma \vdash e_n : t_n}
{\Gamma \vdash \texttt{begin}\ e_1;\dots;e_n\ \texttt{end} : t_n}
$$

**Condicionales y ciclo.**

$$
\dfrac{\Gamma \vdash c : \texttt{bool} \quad \Gamma \vdash c_i : \texttt{bool} \quad \Gamma \vdash t_0 : s_0,\ \Gamma \vdash t_i : s_i,\ \Gamma \vdash e : s_e}
{\Gamma \vdash \texttt{if}\ c\ \texttt{then}\ t_0\ (\texttt{elif}\ c_i\ \texttt{then}\ t_i)^*\ \texttt{else}\ e : s_0 \sqcup s_1 \sqcup \cdots \sqcup s_e}
$$

$$
\dfrac{\Gamma \vdash c : \texttt{bool} \quad \Gamma \vdash b : t}
{\Gamma \vdash \texttt{while}\ c\ \texttt{do}\ b\ \texttt{end} : \texttt{unit}}
$$

**Referencias.**

$$
\dfrac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{ref}(e) : \texttt{ref}(t)}
\qquad
\dfrac{\Gamma \vdash e : \texttt{ref}(t)}{\Gamma \vdash \texttt{deref}(e) : t}
\qquad
\dfrac{\Gamma \vdash e_1 : \texttt{ref}(t) \quad \Gamma \vdash e_2 : t' \quad t' \simeq t}
{\Gamma \vdash \texttt{set}\ e_1 := e_2 : \texttt{unit}}
$$

**Primitivas.** Con $t_1 \sqcup t_2 = \tau$.

$$
\dfrac{\Gamma \vdash e_1 : t_1 \quad \Gamma \vdash e_2 : t_2 \quad t_1 \sqcup t_2 = \tau \in \{\texttt{int},\texttt{float}\}}
{\Gamma \vdash \oplus(e_1, e_2) : \tau}\ (\oplus \in \{+,-,*,/\})
\qquad
\dfrac{\Gamma \vdash e_1 : t_1 \quad \Gamma \vdash e_2 : t_2 \quad t_1 \sqcup t_2 = \texttt{int}}
{\Gamma \vdash \%(e_1, e_2) : \texttt{int}}
$$

$$
\dfrac{t_1 \sqcup t_2 = \tau \in \{\texttt{int},\texttt{float}\}}{\Gamma \vdash \prec(e_1, e_2) : \texttt{bool}}\ (\prec \in \{<,>,\le,\ge\})
\qquad
\dfrac{t_1 \sqcup t_2\ \text{definida}}{\Gamma \vdash \mathrm{eq}(e_1, e_2) : \texttt{bool}}\ (==,\ !=)
$$

$$
\dfrac{\Gamma \vdash e_1, e_2 : \texttt{bool}}{\Gamma \vdash \texttt{and}(e_1,e_2),\ \texttt{or}(e_1,e_2) : \texttt{bool}}
\qquad
\dfrac{\Gamma \vdash e : \texttt{bool}}{\Gamma \vdash \texttt{not}(e) : \texttt{bool}}
$$

$$
\dfrac{\Gamma \vdash e_1, e_2 : \texttt{string}}{\Gamma \vdash \texttt{concat}(e_1,e_2) : \texttt{string}}
\qquad
\dfrac{\Gamma \vdash e : \texttt{string}}{\Gamma \vdash \texttt{length}(e) : \texttt{int}}
\qquad
\dfrac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{to-string}(e) : \texttt{string}}
$$

$$
\dfrac{\Gamma \vdash e : \texttt{string}}{\Gamma \vdash \texttt{to-number}(e) : \texttt{int}}
\qquad
\dfrac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{print}(e) : \texttt{unit}}
$$

**Procedimientos y recursión.**

$$
\dfrac{\Gamma[x_1{:}t_1,\dots,x_n{:}t_n] \vdash b : t}
{\Gamma \vdash \texttt{proc}(x_i{:}t_i)\ b : (t_1,\dots,t_n \to t)}
\qquad
\dfrac{\Gamma \vdash e : (t_1,\dots,t_n \to t) \quad \Gamma \vdash a_i : t_i' \quad t_i' \simeq t_i}
{\Gamma \vdash \texttt{apply}\ e\,(a_1,\dots,a_n) : t}
$$

$$
\dfrac{\Gamma' = \Gamma[f_j : (t_{j1},\dots \to r_j)] \quad \Gamma'[x_{ji}{:}t_{ji}] \vdash b_j : r_j' \quad r_j' \simeq r_j \quad \Gamma' \vdash b : t}
{\Gamma \vdash \texttt{letrec}\ r_j\ f_j(x_{ji}{:}t_{ji}) = b_j\ \texttt{in}\ b : t}
$$

El tipo de cada $f_j$ entra en $\Gamma'$ *antes* de chequear los cuerpos, que es
lo que permite la llamada recursiva y la mutua.

**Transacciones.**

$$
\dfrac{\Gamma \vdash e : s \quad s \simeq \texttt{string}}{\Gamma \vdash \texttt{abort}(e) : \star}
\qquad
\dfrac{\Gamma \vdash b : t_1 \quad \Gamma[m{:}\texttt{string}] \vdash h : t_2}
{\Gamma \vdash \texttt{atomic}\ b\ \texttt{onfail}\ (m)\ h : t_1 \sqcup t_2}
$$

**Registros.** Sea `record R { f_1 : t_1, ..., f_n : t_n }` una declaración.

$$
\dfrac{\{g_1,\dots,g_n\} = \{f_1,\dots,f_n\}\ \text{sin repetidos} \quad \Gamma \vdash e_i : s_i \quad s_i \simeq t_{\pi(i)}}
{\Gamma \vdash \texttt{new}\ R\ \{g_i = e_i\} : R}
\qquad
\dfrac{\Gamma \vdash e : R \quad R\ \text{declara}\ f : t}{\Gamma \vdash \texttt{field}(e, f) : t}
$$

**Errores.** El chequeador reporta el primer error que encuentra, con la forma
"*donde*: se esperaba *T* y se encontró *U*" (`error-de-tipo`), por ejemplo
`set: se esperaba bool y se encontró int` para el ejemplo 9 del anexo. Un
programa mal tipado no se evalúa: `interpretar` llama a `chequear-programa` antes
de `value-of`.

### 3.7 Alcance y límites conocidos del chequeador

Estas son las diferencias entre lo que el chequeador acepta y lo que la
ejecución puede hacer. Se documentan porque limitan lo que se puede afirmar
(no se demuestra solidez completa del chequeador):

1. **`to-number`.** El chequeador le asigna tipo `int`, pero la ejecución
   (`a-numero`) devuelve un flotante si el texto es de flotante (por ejemplo
   `"3.5"`). Un programa puede pasar el chequeo y producir un flotante donde se
   esperaba un entero.
2. **`==` y `!=`.** El chequeador acepta dos operandos de cualquier tipo
   igual, incluso procedimientos o registros, pero `valores-iguales?` en
   ejecución levanta error para ellos.
3. **`abort` fuera de un `atomic`.** Tiene tipo $\star$ y pasa el chequeo; en
   ejecución detiene el programa con error, tal como pide el enunciado.
4. **Tipo comodín.** $\star$ solo se acepta en el nivel superior de un tipo:
   no se propaga dentro de `ref` ni de `proc`.
5. **División y resto por cero.** Son errores de ejecución: el chequeador no
   puede saber el valor de un divisor.

Todo lo demás (identificadores sin ligar, operandos de tipos distintos,
pruebas que no son booleanas, campos de registro, aridad) se rechaza antes de
evaluar.

### 3.8 Decisiones de diseño de las primitivas y casos límite

**Booleanas.** `and` y `or` evalúan **sus dos operandos** antes de combinarlos (los
argumentos de toda primitiva se evalúan con `evaluar-lista`): no hay
cortocircuito, y `and(false, abort("x"))` aborta. `not` exige un booleano. Un
operando no booleano da error (`valor->bool`).

**Relacionales.** `<`, `>`, `<=` y `>=` aceptan dos enteros o dos flotantes. `==`
y `!=` comparan entero con entero, flotante con flotante, cadena con cadena,
carácter con carácter, booleano con booleano, `unit` con `unit` y referencia con
referencia (igualdad de índice); entre valores de constructores distintos
da falso, salvo procedimientos y registros, que dan error. El chequeador
rechaza antes los programas que comparan tipos distintos.

**Cadenas.** Una cadena es un `str-val` con una cadena de Racket **sin
comillas**: el token las trae y `quitar-comillas` las quita al evaluar. No hay
secuencias de escape, así que una cadena no puede contener `"`. Un carácter es
un `char-val`. `length` es `string-length` (cuenta caracteres) y `concat` es
`string-append`. `to-string` usa `valor->texto`: enteros y flotantes con
`number->string`, `true`/`false`, `unit`, la cadena sin comillas, el
carácter, `ref(n)` para una referencia y `<procedimiento>` o
`<registro R>` para el resto. `to-number` usa `string->number` de Racket; una
cadena que no es numérica da error.

**`print`.** Escribe `valor->texto` seguido de un salto de línea y devuelve
`unit`. La salida **no forma parte del almacén**: un bloque que aborta
no la deshace (ejemplo 8 del anexo).

**Casos límite.**

| Expresión | Resultado |
|---|---|
| `/(7, 2)` | `3` (división entera, truncada hacia cero) |
| `/(-7, 2)` | `-3` |
| `%(-7, 2)` | `-1` (el signo es el del dividendo) |
| `/(1, 0)`, `%(1, 0)` | error de división por cero |
| `/(1.0, 0.0)` | error de división por cero |
| `/(7.0, 2.0)` | `3.5` |
| `+(1, 2.0)` | rechazado por el chequeador (se esperaba int y se encontró float) |
| `concat("a", "b")` | `"ab"` |
| `length("")` | `0` |
| `to-string(true)` | `"true"` |
| `to-number("42")` | `42` |
| `to-number("abc")` | error |
| `if 1 then 2 else 3 end` | rechazado por el chequeador (la prueba debe ser bool) |

### 3.9 Flujo de control

**`if` / `elif` / `else`.** Las pruebas se evalúan en orden y solo hasta la
primera verdadera; las ramas restantes y sus pruebas no se evalúan.

```mermaid
flowchart TD
  A["evaluar prueba"] --> B{"es booleana"}
  B -- no --> E["eopl:error"]
  B -- si --> C{"vale true"}
  C -- si --> D["evaluar rama then"]
  C -- no --> F{"quedan elif"}
  F -- si --> G["siguiente prueba elif"]
  G --> B
  F -- no --> H["evaluar rama else"]
```

**`while`.** Cada iteración evalúa la condición antes del cuerpo.

```mermaid
flowchart TD
  A["evaluar condicion"] --> B{"es booleana"}
  B -- no --> E["eopl:error"]
  B -- si --> C{"vale true"}
  C -- si --> D["evaluar cuerpo"]
  D --> A
  C -- no --> F["devolver unit"]
```

**`atomic` / `abort`.** El cuerpo corre con una transacción abierta; el
manejador corre después de cerrarla.

```mermaid
flowchart TD
  A["abrir transaccion"] --> B["evaluar cuerpo"]
  B --> C{"termino con abort"}
  C -- no --> D["confirmar y devolver valor"]
  C -- si --> E["revertir al estado de entrada"]
  E --> F["evaluar manejador con m ligado al mensaje"]
  F --> G["devolver valor del manejador"]
```

---

## 4. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 2.2 (representaciones del ambiente),
  3.4 (`letrec` y ambientes recursivos), 4.2 (`EXPLICIT-REFS`), 4.3
  (`IMPLICIT-REFS`), 4.5 (variaciones en el paso de parámetros: paso por
  referencia) y 7.3 (chequeo de tipos). Apéndice B (SLLGEN).
- Enunciado del proyecto final de TxLang-UV, Universidad del Valle, 2026
  (secciones 2 a 4 y anexo de ejemplos).
- Código del repositorio: `src/ambiente.rkt`, `src/almacen.rkt`,
  `src/interprete.rkt`, `src/registros.rkt`, `src/tipos.rkt` y
  `src/unparse.rkt`.
