#lang eopl
;Autores: Samuel Garcia Parra 2459476, Juan Sebastian Navarrete Rada 2459562

#|
  TAD almacén con transacciones.
  Interfaz: initialize-store!, newref!, deref-ref, setref!,
            almacen-tamano, contenido-almacen,
            abrir-transaccion!, confirmar-transaccion!,
            revertir-transaccion!, transaccion-activa?.
  Cada transacción guarda el tamaño del almacén al entrar y un diario con
  el valor anterior de cada celda, anotado en la primera escritura.
  Revertir restaura el diario y recorta el almacén a ese tamaño: así las
  celdas creadas dentro desaparecen.
|#

(require "valores.rkt")
(provide (all-defined-out))

(define the-store 'sin-inicializar)
(define the-transacciones '())

(define-datatype transaccion transaccion?
  (una-transaccion (tamano integer?) (diario list?)))

(define initialize-store!
  (lambda ()
    (begin
      (set! the-store '())
      (set! the-transacciones '()))))

(define verificar-inicializado
  (lambda (quien)
    (if (list? the-store)
        #t
        (eopl:error quien "el almacén no está inicializado"))))

(define almacen-tamano
  (lambda ()
    (begin
      (verificar-inicializado 'almacen-tamano)
      (length the-store))))

(define contenido-almacen
  (lambda ()
    (begin
      (verificar-inicializado 'contenido-almacen)
      the-store)))

(define referencia-valida?
  (lambda (r)
    (and (list? the-store)
         (integer? r)
         (>= r 0)
         (< r (length the-store)))))

;; newref! : valor -> entero
(define newref!
  (lambda (v)
    (begin
      (verificar-inicializado 'newref!)
      (if (valor? v)
          (let ((n (length the-store)))
            (begin
              (set! the-store (append the-store (list v)))
              n))
          (eopl:error 'newref! "solo se guardan valores del lenguaje: ~s" v)))))

;; deref-ref : entero -> valor
(define deref-ref
  (lambda (r)
    (begin
      (verificar-inicializado 'deref-ref)
      (if (referencia-valida? r)
          (list-ref the-store r)
          (eopl:error 'deref-ref "referencia inválida: ~s" r)))))

;; setref! : entero x valor -> (efecto)
;; Anota el valor anterior en el diario antes de escribir.
(define setref!
  (lambda (r v)
    (begin
      (verificar-inicializado 'setref!)
      (if (referencia-valida? r)
          (begin
            (tx-anotar! r)
            (escribir-celda! r v))
          (eopl:error 'setref! "referencia inválida: ~s" r)))))

;; escribir-celda! : escritura cruda, sin diario (la usa revertir)
(define escribir-celda!
  (lambda (r v)
    (set! the-store (reemplazar-nth the-store r v))))

(define reemplazar-nth
  (lambda (lista n v)
    (if (= n 0)
        (cons v (cdr lista))
        (cons (car lista) (reemplazar-nth (cdr lista) (- n 1) v)))))

;;; ----------------------------------------------------------
;;; Transacciones
;;; ----------------------------------------------------------

(define transaccion-activa?
  (lambda () (not (null? the-transacciones))))

;; tx-buscar : entero x diario -> par o #f
(define tx-buscar
  (lambda (r diario)
    (cond ((null? diario) #f)
          ((= (car (car diario)) r) (car diario))
          (else (tx-buscar r (cdr diario))))))

;; tx-anotar! : guarda el valor anterior si es la primera escritura de la
;; transacción actual y la celda ya existía al entrar.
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

(define abrir-transaccion!
  (lambda ()
    (begin
      (verificar-inicializado 'abrir-transaccion!)
      (set! the-transacciones
            (cons (una-transaccion (length the-store) '())
                  the-transacciones)))))

;; tx-fusionar : diarioHija x diarioPadre x tamanoPadre -> diario
;; Pasa al padre lo que él aún no había anotado y que existía al entrar.
(define tx-fusionar
  (lambda (diario-h diario-p tam-p)
    (cond ((null? diario-h) diario-p)
          ((and (< (car (car diario-h)) tam-p)
                (not (tx-buscar (car (car diario-h)) diario-p)))
           (tx-fusionar (cdr diario-h) (cons (car diario-h) diario-p) tam-p))
          (else (tx-fusionar (cdr diario-h) diario-p tam-p)))))

(define tx-pasar-al-padre!
  (lambda (diario-h)
    (if (null? the-transacciones)
        #t
        (cases transaccion (car the-transacciones)
          (una-transaccion (tam-p diario-p)
            (set! the-transacciones
                  (cons (una-transaccion
                         tam-p (tx-fusionar diario-h diario-p tam-p))
                        (cdr the-transacciones))))))))

(define confirmar-transaccion!
  (lambda ()
    (if (null? the-transacciones)
        (eopl:error 'confirmar-transaccion! "no hay transacción abierta")
        (cases transaccion (car the-transacciones)
          (una-transaccion (tamano diario)
            (begin
              (set! the-transacciones (cdr the-transacciones))
              (tx-pasar-al-padre! diario)))))))

;; tx-restaurar! : devuelve cada celda del diario a su valor anterior
(define tx-restaurar!
  (lambda (diario)
    (if (null? diario)
        #t
        (begin
          (escribir-celda! (car (car diario)) (cdr (car diario)))
          (tx-restaurar! (cdr diario))))))

;; tx-tomar : lista x entero -> los primeros n elementos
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