#lang eopl
;Autores: Adriana Milena Noscue Dagua 2477336, Sebastian Cucalon Astorquiza 2477344
;Santiago Torres Rojas 2380301, Nicolle Camila Hoyos Puin 2380608

(provide (all-defined-out))

#|TAD almacén: liga referencias a valores. Es independiente del ambiente.

   Representación (privada): vector que crece al llenarse, más un
   contador de celdas usadas. Una referencia es un entero (índice).
   Además, una pila de transacciones: cada una guarda 'base' (celdas
   usadas al abrirla) y un log de deshacer con pares (ref . valor-anterior),
   el más reciente primero.

   Interfaz:
   inicializar-almacen! : () -> void
   nueva-celda          : valor -> referencia
   leer-celda           : referencia -> valor
   escribir-celda!      : referencia x valor -> void
   hay-transaccion?     : () -> bool
   abrir-transaccion!   : () -> void
   confirmar-transaccion! : () -> void
   revertir-transaccion!  : () -> void|#

(define el-almacen (make-vector 16 0))
(define celdas-usadas 0)

;; transaccion: base = celdas-usadas al abrir; log = (ref . valor-anterior)
(define-datatype transaccion transaccion?
  (una-transaccion
   (base integer?)
   (log (list-of pair?))))

(define pila-transacciones '())

; inicializar-almacen!: -> void
(define inicializar-almacen!
  (lambda ()
    (set! el-almacen (make-vector 16 0))
    (set! celdas-usadas 0)
    (set! pila-transacciones '())))

; crecer-almacen!: -> void
(define crecer-almacen!
  (lambda ()
    (let* ((n (vector-length el-almacen))
           (nuevo (make-vector (* 2 n) 0)))
      (letrec ((copiar (lambda (i)
                         (if (< i n)
                             (begin (vector-set! nuevo i (vector-ref el-almacen i))
                                    (copiar (+ i 1)))
                             (set! el-almacen nuevo)))))
        (copiar 0)))))

; nueva-celda: valor -> referencia
(define nueva-celda
  (lambda (val)
    (if (= celdas-usadas (vector-length el-almacen))
        (crecer-almacen!)
        #t)
    (let ((ref celdas-usadas))
      (vector-set! el-almacen ref val)
      (set! celdas-usadas (+ celdas-usadas 1))
      ref)))

; verificar-referencia: symbol x any -> #t | error
(define verificar-referencia
  (lambda (quien ref)
    (if (and (integer? ref) (>= ref 0) (< ref celdas-usadas))
        #t
        (eopl:error quien "Referencia inválida: ~s" ref))))

; leer-celda: referencia -> valor
(define leer-celda
  (lambda (ref)
    (verificar-referencia 'leer-celda ref)
    (vector-ref el-almacen ref)))

; escribir-celda!: referencia x valor -> void
; Si hay transacción abierta, antes de escribir guarda el valor anterior.
(define escribir-celda!
  (lambda (ref val)
    (verificar-referencia 'escribir-celda! ref)
    (registrar-escritura! ref)
    (vector-set! el-almacen ref val)))

;; ==========================================================
;; Transacciones
;; ==========================================================

; hay-transaccion?: -> bool
(define hay-transaccion?
  (lambda () (not (null? pila-transacciones))))

; abrir-transaccion!: -> void
(define abrir-transaccion!
  (lambda ()
    (set! pila-transacciones
          (cons (una-transaccion celdas-usadas '()) pila-transacciones))))

; registrar-escritura!: referencia -> void
; Propósito: en la transacción activa, guarda el valor anterior de la celda
; solo en su PRIMERA escritura, y solo si la celda ya existía al abrirla
; (las celdas creadas dentro se descartan enteras al revertir).
(define registrar-escritura!
  (lambda (ref)
    (if (hay-transaccion?)
        (cases transaccion (car pila-transacciones)
          (una-transaccion (base log)
            (if (and (< ref base) (not (assv ref log)))
                (set! pila-transacciones
                      (cons (una-transaccion
                             base
                             (cons (cons ref (vector-ref el-almacen ref)) log))
                            (cdr pila-transacciones)))
                #t)))
        #t)))

; confirmar-transaccion!: -> void
; Propósito: cierra la transacción activa dejando las escrituras. Si hay padre,
; le pasa el log de la hija (el padre debe poder deshacerlas si luego aborta).
(define confirmar-transaccion!
  (lambda ()
    (if (not (hay-transaccion?))
        (eopl:error 'confirmar-transaccion! "No hay transacción abierta")
        (let ((resto (cdr pila-transacciones)))
          (if (null? resto)
              (set! pila-transacciones '())
              (cases transaccion (car pila-transacciones)
                (una-transaccion (base-hija log-hija)
                  (cases transaccion (car resto)
                    (una-transaccion (base-padre log-padre)
                      (set! pila-transacciones
                            (cons (una-transaccion
                                   base-padre
                                   (append (filtrar-log log-hija base-padre log-padre)
                                           log-padre))
                                  (cdr resto))))))))))))

; filtrar-log: log x int x log -> log
; Deja las entradas de la hija que el padre necesita: celdas anteriores al
; padre y que el padre no haya registrado ya (el padre conserva el valor más viejo).
(define filtrar-log
  (lambda (log-hija base-padre log-padre)
    (cond ((null? log-hija) '())
          ((and (< (car (car log-hija)) base-padre)
                (not (assv (car (car log-hija)) log-padre)))
           (cons (car log-hija)
                 (filtrar-log (cdr log-hija) base-padre log-padre)))
          (else (filtrar-log (cdr log-hija) base-padre log-padre)))))

; revertir-transaccion!: -> void
; Propósito: restaura las celdas del log en orden inverso al de escritura,
; descarta las celdas creadas dentro y cierra la transacción activa.
(define revertir-transaccion!
  (lambda ()
    (if (not (hay-transaccion?))
        (eopl:error 'revertir-transaccion! "No hay transacción abierta")
        (cases transaccion (car pila-transacciones)
          (una-transaccion (base log)
            (begin
              (restaurar-log! log)
              (set! celdas-usadas base)
              (set! pila-transacciones (cdr pila-transacciones))))))))

; restaurar-log!: log -> void (el log viene del más reciente al más antiguo)
(define restaurar-log!
  (lambda (log)
    (if (null? log)
        #t
        (begin
          (vector-set! el-almacen (car (car log)) (cdr (car log)))
          (restaurar-log! (cdr log))))))