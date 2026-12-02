#lang eopl
;Autores: Samuel Garcia Parra 2459476, Juan Sebastian Navarrete Rada 2459562
 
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
 
;; --- Literales ---
;; Salida esperada: el texto del valor. 42 -> 42, -7 -> -7, 3.14 -> 3.14,
;; "hola" -> hola (sin comillas), 'a' -> a, true -> true, false -> false,
;; unit -> unit.
;; Casos límite: -7 se lee como un solo token (entero negativo); los dos
;; comentarios, // y #| ... |#, se ignoran antes de leer el literal.
(prueba "literal entero" "42" "42")
(prueba "literal negativo" "-7" "-7")
(prueba "literal flotante" "3.14" "3.14")
(prueba "literal cadena" "\"hola\"" "hola")
(prueba "literal caracter" "'a'" "a")
(prueba "literal true" "true" "true")
(prueba "literal false" "false" "false")
(prueba "literal unit" "unit" "unit")
(prueba "comentarios de linea y bloque" "// hola
#| bloque |#
42" "42")
 
;; --- unparse ---
;; Salida esperada: unparse(scan&parse(t)) = u y unparse(scan&parse(u)) = u,
;; es decir, el texto que produce vuelve a parsear al mismo texto.
;; Casos límite: los comentarios no forman parte del árbol, así que unparse
;; no los reproduce (unparse de "// hola #| bloque |# 42" es "42"); las
;; anotaciones de tipo de proc y letrec sí se conservan.
(ida-y-vuelta "unparse de un literal" "42")
(ida-y-vuelta "unparse let" "let a = 1, b = 2 in +(a, b) end")
(ida-y-vuelta "unparse if con elif" "if true then 1 elif false then 2 else 3 end")
(ida-y-vuelta "unparse while" "while true do 1 end")
(ida-y-vuelta "unparse proc con tipos" "proc (x: int, r: ref(int)) x end")
(ida-y-vuelta "unparse letrec" "letrec int f (n: int) = n in apply f (1) end")
(ida-y-vuelta "unparse begin" "begin 1; 2; 3 end")
(ida-y-vuelta "unparse set y deref" "let c = ref(0) in begin set c := 5; deref(c) end end")
(ida-y-vuelta "unparse comentarios" "// hola
#| bloque |#
42")
(ida-y-vuelta "unparse cadena" "\"hola\"")
(ida-y-vuelta "unparse atomic" "atomic 1 onfail (m) 2 end")
 
;; --- let, begin, if, while ---
;; Salida esperada: let y suma -> 3; begin -> el último valor (3); if -> la
;; rama elegida (1, 2 o 3); while falso -> unit.
;; Casos límite: las ligaduras de un mismo let no se ven entre sí
;; ("let a = 1 in let a = 2, b = a in b end end" da 1, no 2); una prueba
;; de if o de while que no sea booleana se rechaza con eopl:error; una
;; variable no ligada se rechaza.
(prueba "let y suma" "let a = 1, b = 2 in +(a, b) end" "3")
(prueba "let y suma sin primitivas" "let a = 5 in a end" "5")
(prueba "let paralelo" "let a = 1 in let a = 2, b = a in b end end" "1")
(prueba-rechazo "variable no ligada" "x")
(prueba "begin devuelve el último" "begin 1; 2; 3 end" "3")
(prueba "if verdadero" "if true then 1 else 2 end" "1")
(prueba "if con elif" "if false then 1 elif true then 2 else 3 end" "2")
(prueba "if else" "if false then 1 elif false then 2 else 3 end" "3")
(prueba-rechazo "if con prueba no booleana" "if 1 then 2 else 3 end")
(prueba "while falso devuelve unit" "while false do 1 end" "unit")
(prueba-rechazo "while no booleano" "while 1 do 2 end")
 
;; --- Primitivas numéricas ---
;; Salida esperada: +(2,3) -> 5; *(-(10,4),7) -> 42; /(7,2) -> 3;
;; %(7,3) -> 1; +(1.5,2.5) -> 4.0; *(2.5,2.0) -> 5.0; /(7.0,2.0) -> 3.5.
;; Casos límite: /(-7,2) -> -3 (la división entera trunca hacia cero);
;; división por cero, entera o flotante, y módulo por cero se rechazan en
;; ejecución (el chequeador los deja pasar: es un error de valores, no de
;; tipos); % sobre flotantes, int con float y la aridad incorrecta se
;; rechazan.
(prueba "suma" "+(2, 3)" "5")
(prueba "resta y mult" "*(-(10, 4), 7)" "42")
(prueba "division entera" "/(7, 2)" "3")
(prueba "division entera negativa" "/(-7, 2)" "-3")
(prueba "modulo" "%(7, 3)" "1")
(prueba "suma de flotantes" "+(1.5, 2.5)" "4.0")
(prueba "mult de flotantes" "*(2.5, 2.0)" "5.0")
(prueba "division flotante" "/(7.0, 2.0)" "3.5")
(prueba-rechazo "division por cero" "/(1, 0)")
(prueba-rechazo "division flotante por cero" "/(1.0, 0.0)")
(prueba-rechazo "modulo por cero" "%(5, 0)")
(prueba-rechazo "modulo de flotantes" "%(5.0, 2.0)")
(prueba-rechazo "suma int y bool" "+(1, true)")
(prueba-rechazo "suma int y float" "+(1, 2.0)")
(prueba-rechazo "suma con aridad incorrecta" "+(1)")
 
;; --- Primitivas relacionales y booleanas ---
;; Salida esperada: >(3,2) -> true; <=(3,2) -> false; >=(2,2) -> true;
;; <(1,2) -> true; ==(2,2) -> true; !=(2,2) -> false; and(true,false) ->
;; false; or(true,false) -> true; not(false) -> true.
;; Casos límite: == compara cadenas; == entre int y float se rechaza;
;; < sobre booleanos se rechaza; and, or y not exigen booleanos en todos
;; sus operandos (and(true, 1) y not(1) se rechazan).
(prueba "mayor" ">(3, 2)" "true")
(prueba "menor-igual falso" "<=(3, 2)" "false")
(prueba "mayor-igual" ">=(2, 2)" "true")
(prueba "menor" "<(1, 2)" "true")
(prueba "igualdad" "==(2, 2)" "true")
(prueba "diferente" "!=(2, 2)" "false")
(prueba "igualdad de cadenas" "==(\"a\", \"a\")" "true")
(prueba-rechazo "igualdad entre tipos distintos" "==(1, 1.0)")
(prueba-rechazo "relacional sobre booleanos" "<(true, false)")
(prueba "and" "and(true, false)" "false")
(prueba "or" "or(true, false)" "true")
(prueba "not" "not(false)" "true")
(prueba-rechazo "and valida los dos operandos" "and(true, 1)")
(prueba-rechazo "not sobre un entero" "not(1)")
 
;; --- Cadenas, conversión y print ---
;; Salida esperada: concat("ho","la") -> hola; length("hola") -> 4;
;; to-string(42) -> 42; to-number("42") -> 42; to-number("3.5") -> 3.5;
;; print(...) devuelve unit y escribe en la consola.
;; Casos límite: to-number("abc"), length de un entero y concat con un
;; entero se rechazan. Limitación conocida: el chequeador tipa to-number
;; como int, pero en ejecución to-number("3.5") produce un flotante.
(prueba "concat" "concat(\"ho\", \"la\")" "hola")
(prueba "length" "length(\"hola\")" "4")
(prueba-rechazo "length sobre un entero" "length(5)")
(prueba-rechazo "concat con un entero" "concat(\"a\", 1)")
(prueba "to-string de entero" "to-string(42)" "42")
(prueba "to-string de booleano" "to-string(true)" "true")
(prueba "to-number entero" "to-number(\"42\")" "42")
(prueba "to-number flotante" "to-number(\"3.5\")" "3.5")
(prueba-rechazo "to-number invalido" "to-number(\"abc\")")
(prueba "print devuelve unit" "print(\"hola\")" "unit")
 
;; --- ref, deref y set ---
;; Salida esperada: dos escrituras sobre una celda -> 2; alias de celda -> 9;
;; set devuelve unit; el ciclo que suma 0..4 -> 10.
;; Casos límite: dos identificadores ligados a la misma celda ven la misma
;; escritura (el identificador no cambia, cambia la celda); deref(5) y
;; set 5 := 1 se rechazan porque 5 no es una referencia.
(prueba "una celda" "let c = ref(0) in begin set c := 5; deref(c) end end" "5")
(prueba "dos escrituras"
  "let c = ref(0) in begin set c := +(deref(c), 1); set c := +(deref(c), 1); deref(c) end end"
  "2")
(prueba "alias de celda"
  "let a = ref(1) in let b = a in begin set b := 9; deref(a) end end end"
  "9")
(prueba "set devuelve unit" "let c = ref(0) in set c := 1 end" "unit")
(prueba-rechazo "deref de no referencia" "deref(5)")
(prueba-rechazo "set sobre no referencia" "set 5 := 1")
(prueba "while con contador"
  "let i = ref(0), s = ref(0) in begin while <(deref(i), 5) do begin set s := +(deref(s), deref(i)); set i := +(deref(i), 1) end end; deref(s) end end"
  "10")
 
;; --- Procedimientos y clausuras ---
;; Salida esperada: apply de un proc anónimo -> 7; proc ligado con let -> 42;
;; referencia como argumento (duplicar dos veces la celda de 10) -> 40.
;; Casos límite: alcance léxico (la clausura recuerda x = 5, no el x = 100
;; del sitio de la llamada: da 6); aridad incorrecta y apply de algo que
;; no es procedimiento se rechazan.
(prueba "apply de proc anonimo" "apply proc (x: int, y: int) -(x, y) end (10, 3)" "7")
(prueba "proc ligado con let" "let f = proc (x: int) +(x, 1) end in apply f (41) end" "42")
(prueba "alcance lexico"
  "let x = 5 in let f = proc (y: int) +(x, y) end in let x = 100 in apply f (1) end end end"
  "6")
(prueba "referencia como argumento"
  "let celda = ref(10), duplicar = proc (r: ref(int)) set r := *(deref(r), 2) end in begin apply duplicar (celda); apply duplicar (celda); deref(celda) end end"
  "40")
(prueba-rechazo "aridad incorrecta" "apply proc (x: int) x end (1, 2)")
(prueba-rechazo "apply de no procedimiento" "apply 5 (1)")
 
;; --- letrec ---
;; Salida esperada: factorial de 5 -> 120; fibonacci de 10 -> 55; even(10)
;; -> true; odd(7) -> true.
;; Casos límite: recursión mutua en un mismo letrec (even y odd se llaman
;; entre sí).
(prueba "factorial"
  "letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end"
  "120")
(prueba "fibonacci"
  "letrec int fib (n: int) = if <(n, 2) then n else +(apply fib (-(n, 1)), apply fib (-(n, 2))) end in apply fib (10) end"
  "55")
(prueba "even/odd mutuas (even)"
  "letrec bool even (n: int) = if ==(n, 0) then true else apply odd (-(n, 1)) end bool odd (n: int) = if ==(n, 0) then false else apply even (-(n, 1)) end in apply even (10) end"
  "true")
(prueba "even/odd mutuas (odd)"
  "letrec bool even (n: int) = if ==(n, 0) then true else apply odd (-(n, 1)) end bool odd (n: int) = if ==(n, 0) then false else apply even (-(n, 1)) end in apply odd (7) end"
  "true")
 
;; --- Pruebas del TAD almacén ---
;; Salida esperada: newref! devuelve índices consecutivos (0, 1); setref!
;; cambia solo la celda indicada; almacen-tamano cuenta las celdas.
;; Casos límite: deref-ref y setref! sobre una referencia inexistente (50)
;; fallan; newref! rechaza lo que no es un valor del lenguaje.
(initialize-store!)
(let ((r0 (newref! (int-val 10)))
      (r1 (newref! (int-val 20))))
  (begin
    (verificar "newref! da índices consecutivos"
               (string-append (number->string r0) (number->string r1)) "01")
    (verificar "deref-ref lee la celda"
               (valor->texto (deref-ref r1)) "20")
    (setref! r0 (int-val 99))
    (verificar "setref! escribe la celda"
               (valor->texto (deref-ref r0)) "99")
    (verificar "setref! no toca otras celdas"
               (valor->texto (deref-ref r1)) "20")
    (verificar "almacen-tamano cuenta las celdas"
               (number->string (almacen-tamano)) "2")))
 
(verificar "deref-ref de referencia inexistente falla"
           (with-handlers ((exn:fail? (lambda (e) "ERROR")))
             (begin (deref-ref 50) "no falló"))
           "ERROR")
(verificar "setref! de referencia inexistente falla"
           (with-handlers ((exn:fail? (lambda (e) "ERROR")))
             (begin (setref! 50 (int-val 1)) "no falló"))
           "ERROR")
(verificar "newref! rechaza lo que no es valor"
           (with-handlers ((exn:fail? (lambda (e) "ERROR")))
             (begin (newref! 5) "no falló"))
           "ERROR")
 
;;; ==========================================================
;;; Segunda entrega: transacciones, registros y tipos
;;; ==========================================================

(eopl:printf "~%== Segunda entrega ==~%")

;; --- Pruebas del ambiente de tipos y la igualdad (Juan Sebastian Navarrete) ---

;; --- Registros ---
;; Salida esperada: new P { x = 1, y = true } y field(p, x) -> 1; el
;; registro, como valor, se muestra "<registro P>"; su tipo es P.
;; Casos límite: los campos pueden darse en cualquier orden; el registro es
;; inmutable pero la celda que guarda un campo ref sí es mutable.
(prueba "record: new y field"
  "record P { x: int, y: bool }
let p = new P { x = 1, y = true } in field(p, x) end"
  "1")
(prueba "record: campos en cualquier orden"
  "record P { x: int, y: bool }
let p = new P { y = true, x = 7 } in field(p, x) end"
  "7")
(prueba "record: la celda del campo es mutable"
  "record C { saldo: ref(int) }
let c = new C { saldo = ref(5) } in
  begin set field(c, saldo) := 9; deref(field(c, saldo)) end
end"
  "9")
(prueba "record: un registro es un valor"
  "record P { x: int } new P { x = 1 }" "<registro P>")
(prueba-tipo "record: tipo de new" "record P { x: int } new P { x = 1 }" "P")
(prueba-tipo "record: tipo de field"
  "record P { x: int, y: bool } let p = new P { x = 1, y = true } in field(p, y) end"
  "bool")

;; --- Registros mal formados o mal tipados ---
(prueba-tipo "error: new sin un campo"
  "record P { x: int, y: bool } new P { x = 1 }"
  "ERROR: new: falta el campo y del registro P")
(prueba-tipo "error: new con un campo sobrante"
  "record P { x: int, y: bool } new P { x = 1, y = true, z = 2 }"
  "ERROR: new: el registro P no declara el campo z")
(prueba-tipo "error: new con un campo repetido"
  "record P { x: int, y: bool } new P { x = 1, x = 2, y = true }"
  "ERROR: new: el campo x está repetido en P")
(prueba-tipo "error: campo con tipo equivocado"
  "record P { x: int, y: bool } new P { x = true, y = true }"
  "ERROR: chequeador: new P (campo x): se esperaba int y se encontró bool")
(prueba-tipo "error: field de un campo inexistente"
  "record P { x: int } let p = new P { x = 1 } in field(p, z) end"
  "ERROR: chequeador: field: el registro P no declara el campo z")
(prueba-tipo "error: field sobre algo que no es registro" "field(5, x)"
  "ERROR: chequeador: field: se esperaba registro y se encontró int")
(prueba-tipo "error: new de un registro no declarado" "new Q { x = 1 }"
  "ERROR: registro: el registro Q no está declarado")


;; --- Registros: casos límite (Samuel García) ---
;; Salida esperada: new de un registro con campo ref da el tipo del registro;
;; un campo ref con el valor equivocado se rechaza con el tipo completo
;; (ref(int) contra ref(bool)); los registros se pueden anidar.
;; Limitación conocida: "record P { x: int, x: bool } 1" se acepta con tipo
;; int, o sea que un campo repetido en la declaración no se rechaza; por eso
;; no se fija aquí como prueba.
(prueba-tipo "límite: declaración repetida de un registro"
  "record P { x: int } record P { y: int } 1"
  "ERROR: record: el registro P está declarado dos veces")
(prueba-tipo "límite: campo ref, tipo del new"
  "record C { a: ref(int) } new C { a = ref(1) }" "C")
(prueba-tipo "límite: campo ref con valor mal tipado"
  "record C { a: ref(int) } new C { a = ref(true) }"
  "ERROR: chequeador: new C (campo a): se esperaba ref(int) y se encontró ref(bool)")
(prueba-tipo "límite: set sobre un campo ref con tipo equivocado"
  "record C { a: ref(int) } let c = new C { a = ref(1) } in set field(c, a) := true end"
  "ERROR: chequeador: set: se esperaba int y se encontró bool")
(prueba "límite: registro anidado"
  "record A { x: int } record B { a: A } let b = new B { a = new A { x = 4 } } in field(field(b, a), x) end"
  "4")

;; --- Motor de transacciones (Juan Sebastian Navarrete) ---
(initialize-store!)
(let ((c0 (newref! (int-val 1))))
  (begin
    (abrir-transaccion!)
    (setref! c0 (int-val 2))
    (newref! (int-val 3))
    (revertir-transaccion!)
    (verificar "revertir restaura la celda"
               (valor->texto (deref-ref c0)) "1")
    (verificar "revertir descarta las celdas creadas dentro"
               (number->string (almacen-tamano)) "1")))

(initialize-store!)
(let ((c0 (newref! (int-val 1))))
  (begin
    (abrir-transaccion!)
    (setref! c0 (int-val 2))
    (confirmar-transaccion!)
    (verificar "confirmar deja las escrituras"
               (valor->texto (deref-ref c0)) "2")))

(initialize-store!)
(let ((c0 (newref! (int-val 1))))
  (begin
    (abrir-transaccion!)
    (abrir-transaccion!)
    (setref! c0 (int-val 9))
    (confirmar-transaccion!)
    (revertir-transaccion!)
    (verificar "hija confirmada y padre revierte"
               (valor->texto (deref-ref c0)) "1")))

;; --- atomic y abort con programas ---
;; Salida esperada (valor del programa; entre paréntesis lo que imprime):
;;   ejemplo 2 -> 300 (el bloque devuelve 320)
;;   ejemplo 3 -> 100 (imprime "fondos insuficientes"; el bloque devuelve -1)
;;   ejemplo 4 -> unit (imprime "la hija falla", 2 y 11)
;;   ejemplo 8 -> unit (imprime la frase, 42, "me arrepenti" y 0)
;; Casos límite: dentro del bloque deref ve lo tentativo (7), pero tras
;; abortar la celda vuelve a su valor (1); la celda creada dentro del bloque
;; desaparece (la siguiente ref recibe la posición 1, no la 2); la hija que
;; confirmó se deshace si el padre aborta; un aborto dentro de un manejador
;; lo atrapa el atomic padre; abort fuera de todo atomic se rechaza. Lo que
;; imprime print no se revierte: print no forma parte del almacén.
(prueba "ejemplo 2: transferencia que se confirma"
  "let origen = ref(500), destino = ref(120) in
  begin
    atomic
      begin
        set origen := -(deref(origen), 200);
        set destino := +(deref(destino), 200);
        deref(destino)
      end
    onfail (m) -1
    end;
    deref(origen)
  end
end"
  "300")
(prueba "ejemplo 3: transferencia que se revierte"
  "let saldo = ref(100) in
  begin
    atomic
      begin
        set saldo := -(deref(saldo), 150);
        if <(deref(saldo), 0)
          then abort(\"fondos insuficientes\")
          else deref(saldo)
        end
      end
    onfail (m) begin print(m); -1 end
    end;
    deref(saldo)
  end
end"
  "100")
(prueba "ejemplo 4: transacciones anidadas"
  "let a = ref(1), b = ref(1) in
  begin
    atomic
      begin
        set a := 2;
        atomic
          begin
            set b := 99;
            abort(\"la hija falla\")
          end
        onfail (m) print(m)
        end;
        set b := +(deref(b), 10)
      end
    onfail (m) print(\"aqui no deberia entrar\")
    end;
    print(deref(a));
    print(deref(b))
  end
end"
  "unit")
(prueba "ejemplo 8: lo que la reversion no alcanza"
  "let x = ref(0) in
  begin
    atomic
      begin
        set x := 42;
        print(\"dentro de la transaccion x vale\");
        print(deref(x));
        abort(\"me arrepenti\")
      end
    onfail (m) print(m)
    end;
    print(deref(x))
  end
end"
  "unit")
(prueba "el aborto descarta la celda creada dentro"
  "let r = ref(0) in begin atomic begin ref(5); abort(\"x\") end onfail (m) unit end; ref(9) end end"
  "ref(1)")
(prueba "dentro del bloque deref ve lo tentativo"
  "let c = ref(1) in atomic begin set c := 7; deref(c) end onfail (m) 0 end end"
  "7")
(prueba "tras abortar la celda vuelve a su valor"
  "let c = ref(1) in begin atomic begin set c := 7; abort(\"x\") end onfail (m) 0 end; deref(c) end end"
  "1")
(prueba "el manejador recibe el mensaje" "atomic abort(\"hola\") onfail (m) m end" "hola")
(prueba "hija confirmada y padre aborta"
  "let a = ref(0) in begin atomic begin atomic set a := 5 onfail (m) unit end; abort(\"p\") end onfail (m) unit end; deref(a) end end"
  "0")
(prueba "aborto dentro de un manejador lo atrapa el padre"
  "atomic atomic abort(\"h\") onfail (m) abort(\"m2\") end onfail (m) m end"
  "m2")
(prueba-rechazo "abort fuera de todo atomic" "abort(\"x\")")


;; --- Registros dentro de transacciones (Samuel García) ---
;; Salida esperada: al abortar, la celda que guarda un campo vuelve a su
;; valor de entrada (10); una celda de campo creada dentro del bloque
;; desaparece (el almacén queda con 1 celda, la de r); una hija que aborta
;; solo deshace lo suyo (a = 2 y b = 1, suma 3); una hija que confirmó se
;; deshace si el padre aborta después (a vuelve a 1).
(prueba "límite: el aborto revierte la celda de un campo"
  "record C { saldo: ref(int) }
let c = new C { saldo = ref(10) } in
begin
  atomic begin set field(c, saldo) := 99; abort(\"x\") end onfail (m) unit end;
  deref(field(c, saldo))
end end"
  "10")

(define p2-celda-de-campo-adentro
  "record C { saldo: ref(int) }
let r = ref(0) in
begin
  atomic
    let c = new C { saldo = ref(5) } in
      begin set r := 1; abort(\"x\") end
    end
  onfail (m) unit end;
  deref(r)
end end")
(prueba "límite: celda de campo creada adentro, el aborto no toca a r"
  p2-celda-de-campo-adentro "0")
(verificar "límite: la celda de campo creada adentro desaparece del almacén"
  (begin (intentar p2-celda-de-campo-adentro)
         (number->string (almacen-tamano)))
  "1")

(prueba "límite: la hija aborta y el padre conserva lo suyo"
  "record C { a: ref(int), b: ref(int) }
let c = new C { a = ref(1), b = ref(1) } in
begin
  atomic
    begin
      set field(c, a) := 2;
      atomic begin set field(c, b) := 99; abort(\"hija\") end onfail (m) unit end
    end
  onfail (m) unit end;
  +(deref(field(c, a)), deref(field(c, b)))
end end"
  "3")
(prueba "límite: la hija confirma y el padre aborta después"
  "record C { a: ref(int) }
let c = new C { a = ref(1) } in
begin
  atomic
    begin
      set field(c, a) := 2;
      atomic set field(c, a) := 3 onfail (m) unit end;
      abort(\"padre\")
    end
  onfail (m) unit end;
  deref(field(c, a))
end end"
  "1")

;; --- Reglas de tipo: literales, let, begin, primitivas, if, while ---
;; Salida esperada: el texto del tipo: int, float, string, char, bool, unit;
;; ref(T); (T1, T2 -> T) para procedimientos; el nombre del registro.
;; Casos límite: let tipa sus ligaduras en el ambiente exterior; begin
;; tiene el tipo de su última expresión.
(prueba-tipo "tipo de un entero" "42" "int")
(prueba-tipo "tipo de un flotante" "3.14" "float")
(prueba-tipo "tipo de una cadena" "\"hola\"" "string")
(prueba-tipo "tipo de un caracter" "'a'" "char")
(prueba-tipo "tipo de true" "true" "bool")
(prueba-tipo "tipo de unit" "unit" "unit")
(prueba-tipo "tipo de let" "let a = 1, b = 2.0 in b end" "float")
(prueba-tipo "let tipa las ligaduras en el ambiente exterior"
             "let a = 1 in let a = 2.0, b = a in b end end" "int")
(prueba-tipo "tipo de begin es el del último" "begin 1; true end" "bool")
(prueba-tipo "tipo de suma entera" "+(1, 2)" "int")
(prueba-tipo "tipo de suma flotante" "+(1.5, 2.5)" "float")
(prueba-tipo "tipo de relacional" "<(1, 2)" "bool")
(prueba-tipo "tipo de and" "and(true, false)" "bool")
(prueba-tipo "tipo de concat" "concat(\"a\", \"b\")" "string")
(prueba-tipo "tipo de length" "length(\"hola\")" "int")
(prueba-tipo "tipo de to-string" "to-string(5)" "string")
(prueba-tipo "tipo de print" "print(1)" "unit")
(prueba-tipo "tipo de if" "if true then 1 else 2 end" "int")
(prueba-tipo "tipo de while" "while true do 1 end" "unit")

;; --- Programas mal tipados: el mensaje dice qué esperaba y qué encontró ---
;; Salida esperada: "ERROR: chequeador: <regla>: se esperaba <T1> y se
;; encontró <T2>". Un programa que no pasa el chequeo no se evalúa.
;; Casos límite: aridad de una primitiva, ramas de if de distinto tipo,
;; variable no ligada.
(prueba-tipo "error: suma de int y bool" "+(1, true)"
             "ERROR: chequeador: +: se esperaba int y se encontró bool")
(prueba-tipo "error: suma de int y float" "+(1, 2.0)"
             "ERROR: chequeador: +: se esperaba int y se encontró float")
(prueba-tipo "error: modulo de flotantes" "%(5.0, 2.0)"
             "ERROR: chequeador: %: se esperaba int y se encontró float")
(prueba-tipo "error: relacional sobre booleanos" "<(true, false)"
             "ERROR: chequeador: <: se esperaba int o float y se encontró bool")
(prueba-tipo "error: and con un entero" "and(true, 1)"
             "ERROR: chequeador: and: se esperaba bool y se encontró int")
(prueba-tipo "error: concat con un entero" "concat(\"a\", 1)"
             "ERROR: chequeador: concat: se esperaba string y se encontró int")
(prueba-tipo "error: aridad de la suma" "+(1)"
             "ERROR: chequeador: +: se esperaban 2 argumentos y llegaron 1")
(prueba-tipo "error: prueba del if no booleana" "if 1 then 2 else 3 end"
             "ERROR: chequeador: if (prueba): se esperaba bool y se encontró int")
(prueba-tipo "error: ramas del if de distinto tipo"
             "if true then 1 else \"a\" end"
             "ERROR: chequeador: if (ramas): se esperaba int y se encontró string")
(prueba-tipo "error: condición del while no booleana" "while 1 do 2 end"
             "ERROR: chequeador: while (condición): se esperaba bool y se encontró int")
(prueba-tipo "error: variable no ligada" "x"
             "ERROR: chequeador: variable no ligada: x")

;; --- Reglas de tipo: referencias, proc, apply y letrec ---
;; Salida esperada: ref(1) -> ref(int); ref(ref(1)) -> ref(ref(int));
;; deref de ref(bool) -> bool; set -> unit; proc (x: int) x end -> (int -> int).
;; Casos límite: letrec agrega el tipo declarado al ambiente de tipos antes
;; de chequear el cuerpo, y por eso una función puede llamarse a sí misma.
(prueba-tipo "tipo de ref" "ref(1)" "ref(int)")
(prueba-tipo "tipo de ref de ref" "ref(ref(1))" "ref(ref(int))")
(prueba-tipo "tipo de deref" "let c = ref(true) in deref(c) end" "bool")
(prueba-tipo "tipo de set" "let c = ref(0) in set c := 1 end" "unit")
(prueba-tipo "tipo de proc" "proc (x: int) x end" "(int -> int)")
(prueba-tipo "tipo de proc con dos parametros"
             "proc (x: int, r: ref(int)) deref(r) end" "(int, ref(int) -> int)")
(prueba-tipo "tipo de apply" "apply proc (x: int) +(x, 1) end (2)" "int")
(prueba-tipo "ejemplo 7: referencia como argumento"
             "let celda = ref(10), duplicar = proc (r: ref(int)) set r := *(deref(r), 2) end in begin apply duplicar (celda); deref(celda) end end"
             "int")
(prueba-tipo "ejemplo 6: letrec con tipo declarado"
             "letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end"
             "int")
(prueba-tipo "letrec mutuo"
             "letrec bool even (n: int) = if ==(n, 0) then true else apply odd (-(n, 1)) end bool odd (n: int) = if ==(n, 0) then false else apply even (-(n, 1)) end in apply even (10) end"
             "bool")

;; --- Mal tipados: referencias y funciones ---
;; Salida esperada: el ejemplo 9 se rechaza con "set: se esperaba bool y se
;; encontró int"; su segundo caso, deref(5), con "deref: se esperaba ref(T)
;; y se encontró int".
;; Casos límite: ref(int) y ref(bool) son tipos distintos; aridad y tipo de
;; argumento en apply; cuerpo de letrec distinto al tipo declarado.
(prueba-tipo "ejemplo 9: set de int en ref(bool)"
             "let bandera = ref(true) in set bandera := 1 end"
             "ERROR: chequeador: set: se esperaba bool y se encontró int")
(prueba-tipo "error: ref(int) y ref(bool) son tipos distintos"
             "let c = ref(0) in set c := true end"
             "ERROR: chequeador: set: se esperaba int y se encontró bool")
(prueba-tipo "ejemplo 9 (segundo caso): deref de un entero" "deref(5)"
             "ERROR: chequeador: deref: se esperaba ref(T) y se encontró int")
(prueba-tipo "error: set sobre un entero" "set 5 := 1"
             "ERROR: chequeador: set: se esperaba ref(T) y se encontró int")
(prueba-tipo "error: apply de algo que no es procedimiento" "apply 5 (1)"
             "ERROR: chequeador: apply: se esperaba procedimiento y se encontró int")
(prueba-tipo "error: aridad en apply" "apply proc (x: int) x end (1, 2)"
             "ERROR: chequeador: apply: se esperaban 1 argumentos y llegaron 2")
(prueba-tipo "error: tipo de argumento en apply"
             "apply proc (x: int) x end (true)"
             "ERROR: chequeador: apply (argumento): se esperaba int y se encontró bool")
(prueba-tipo "error: cuerpo de letrec distinto al tipo declarado"
             "letrec int f (n: int) = true in apply f (1) end"
             "ERROR: chequeador: letrec (cuerpo de f): se esperaba int y se encontró bool")

;; --- Reglas de tipo: atomic y abort ---
;; Salida esperada: atomic tiene el tipo común de cuerpo y manejador; el
;; identificador del manejador tiene tipo string; abort tiene el tipo
;; comodín "cualquiera".
;; Casos límite: abort es compatible con cualquier tipo esperado (como rama
;; de un if con rama int, el if da int).
(prueba-tipo "tipo de atomic" "atomic 1 onfail (m) 2 end" "int")
(prueba-tipo "el identificador del manejador es string"
             "atomic 1 onfail (m) length(m) end" "int")
(prueba-tipo "abort es compatible con cualquier tipo" "abort(\"x\")" "cualquiera")
(prueba-tipo "abort como rama de un if"
             "if true then abort(\"x\") else 1 end" "int")
(prueba-tipo "ejemplo 2: transferencia que se confirma"
             "let origen = ref(500), destino = ref(120) in begin atomic begin set origen := -(deref(origen), 200); set destino := +(deref(destino), 200); deref(destino) end onfail (m) -1 end; deref(origen) end end"
             "int")
(prueba-tipo "ejemplo 3: transferencia que se revierte"
             "let saldo = ref(100) in begin atomic begin set saldo := -(deref(saldo), 150); if <(deref(saldo), 0) then abort(\"fondos insuficientes\") else deref(saldo) end end onfail (m) begin print(m); -1 end end; deref(saldo) end end"
             "int")
(prueba-tipo "ejemplo 4: transacciones anidadas"
             "let a = ref(1), b = ref(1) in begin atomic begin set a := 2; atomic begin set b := 99; abort(\"la hija falla\") end onfail (m) print(m) end; set b := +(deref(b), 10) end onfail (m) print(\"aqui no deberia entrar\") end; print(deref(a)); print(deref(b)) end end"
             "unit")
(prueba-tipo "ejemplo 8: lo que la reversion no alcanza"
             "let x = ref(0) in begin atomic begin set x := 42; print(\"dentro\"); print(deref(x)); abort(\"me arrepenti\") end onfail (m) print(m) end; print(deref(x)) end end"
             "unit")

;; --- Mal tipados: atomic y abort ---
;; Salida esperada: abort(1) -> "se esperaba string y se encontró int";
;; cuerpo y manejador de distinto tipo -> error en atomic.
;; Casos límite: el identificador del manejador es string, así que
;; +(m, 1) se rechaza.
(prueba-tipo "error: abort con un entero" "abort(1)"
             "ERROR: chequeador: abort: se esperaba string y se encontró int")
(prueba-tipo "error: cuerpo y manejador de distinto tipo"
             "atomic 1 onfail (m) \"a\" end"
             "ERROR: chequeador: atomic (cuerpo y manejador): se esperaba int y se encontró string")
(prueba-tipo "error: el mensaje del manejador no es un entero"
             "atomic 1 onfail (m) +(m, 1) end"
             "ERROR: chequeador: +: se esperaba string y se encontró int")

(define sn (lambda (b) (if b "si" "no")))

(verificar "tipo=? int con int" (sn (tipo=? (int-tipo) (int-tipo))) "si")
(verificar "tipo=? int con bool" (sn (tipo=? (int-tipo) (bool-tipo))) "no")
(verificar "tipo=? ref(int) con ref(int)"
           (sn (tipo=? (ref-tipo (int-tipo)) (ref-tipo (int-tipo)))) "si")
(verificar "tipo=? ref(int) con ref(bool)"
           (sn (tipo=? (ref-tipo (int-tipo)) (ref-tipo (bool-tipo)))) "no")
(verificar "tipo=? procedimientos iguales"
           (sn (tipo=? (proc-tipo (list (int-tipo)) (bool-tipo))
                       (proc-tipo (list (int-tipo)) (bool-tipo)))) "si")
(verificar "tipo=? procedimientos con retorno distinto"
           (sn (tipo=? (proc-tipo (list (int-tipo)) (bool-tipo))
                       (proc-tipo (list (int-tipo)) (int-tipo)))) "no")
(verificar "tipo=? registros por nombre"
           (sn (tipo=? (registro-tipo 'Cuenta) (registro-tipo 'Cuenta))) "si")
(verificar "comodín compatible con int"
           (sn (tipo-compatible? tipo-cualquiera (int-tipo))) "si")
(verificar "comodín no es igual a int en tipo=?"
           (sn (tipo=? tipo-cualquiera (int-tipo))) "no")

(define tenv-prueba
  (extend-tenv '(x y) (list (int-tipo) (bool-tipo))
               (extend-tenv '(x) (list (string-tipo)) (empty-tenv))))

(verificar "apply-tenv busca el tipo"
           (unparse-tipo (apply-tenv tenv-prueba 'y)) "bool")
(verificar "apply-tenv: la ligadura más reciente tapa a la anterior"
           (unparse-tipo (apply-tenv tenv-prueba 'x)) "int")
(verificar "apply-tenv de variable no ligada falla"
           (with-handlers ((exn:fail? (lambda (e) "ERROR")))
             (begin (apply-tenv tenv-prueba 'z) "no falló"))
           "ERROR")
(verificar "mensaje: dice qué esperaba y qué encontró"
           (with-handlers ((exn:fail? (lambda (e) (exn-message e))))
             (error-de-tipo "set" (int-tipo) (bool-tipo)))
           "chequeador: set: se esperaba int y se encontró bool")

;;; ==========================================================
;;; Resumen
;;; ==========================================================
 
(eopl:printf "~%==========================================~%")
(eopl:printf "  pasadas ~s, fallidas ~s~%" pasadas fallidas)
(eopl:printf "==========================================~%")