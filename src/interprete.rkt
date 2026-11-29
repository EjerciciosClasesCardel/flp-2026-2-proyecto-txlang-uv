#lang eopl
;Autores: Adriana Milena Noscue Dagua 2477336, Sebastian Cucalon Astorquiza 2477344
;Santiago Torres Rojas 2380301, Nicolle Camila Hoyos Puin 2380608

(require "sintaxis.rkt" 
         "valores.rkt" 
         "ambiente.rkt" 
         "primitivas.rkt")

(provide (all-defined-out))

;; ==========================================================
;; Evaluador Principal (value-of) - Punto 7
;; ==========================================================
;; value-of: expresion x ambiente -> valor
(define value-of
  (lambda (exp env)
    (cases expresion exp

      ;; 1. Literales
      (num-exp (n) n)
      (float-exp (n) n)
      (string-exp (s) (substring s 1 (- (string-length s) 1)))
      (char-exp (c) c)
      (true-exp () #t)
      (false-exp () #f)
      (unit-exp () valor-unit)

      ;; 2. Variables
      (var-exp (id)
        (apply-env env id))

      ;; 3. Ligaduras locales (let)
      (let-exp (ids exps body)
        (let ((vals (map (lambda (e) (value-of e env)) exps)))
          (value-of body (extender-ambiente ids vals env))))

      ;; 4. Secuencia (begin)
      (begin-exp (exp1 exps)
        (let loop ((actual exp1)
                   (resto exps))
          (let ((val (value-of actual env)))
            (if (null? resto)
                val
                (loop (car resto) (cdr resto))))))

      ;; 5. Condicional (if / elif / else) con verificación booleana estricta
      (if-exp (test-exp then-exp elif-tests elif-thens else-exp)
        (let ((val-test (value-of test-exp env)))
          (if (not (boolean? val-test))
              (eopl:error 'value-of "La condición del if debe evaluar a booleano, se obtuvo: ~s" val-test)
              (if val-test
                  (value-of then-exp env)
                  (eval-elifs elif-tests elif-thens else-exp env)))))

      ;; 6. Ciclo (while)
      (while-exp (cond-exp body-exp)
        (let loop ()
          (let ((val-cond (value-of cond-exp env)))
            (if (not (boolean? val-cond))
                (eopl:error 'value-of "La condición del while debe evaluar a booleano, se obtuvo: ~s" val-cond)
                (if val-cond
                    (begin
                      (value-of body-exp env)
                      (loop))
                    valor-unit)))))

      ;; 7. Primitivas
      (prim-exp (prim exps)
        (let ((args (map (lambda (e) (value-of e env)) exps)))
          (apply-primitiva prim args)))

<<<<<<< Updated upstream
      ;; PENDIENTE: Tu compañero integrará aquí ref, deref, set, proc, apply y letrec
      (else
       (eopl:error 'value-of "Construcción no implementada en la 1ra entrega: ~s" exp)))))
=======
      ;; 8. Referencias y memoria mutable (ref, deref, set)
      (ref-exp (e)
        (nueva-celda (value-of e env)))

      (deref-exp (e)
        (leer-celda (value-of e env)))

      (set-exp (e1 e2)
        (let ((ref (value-of e1 env))
              (val (value-of e2 env)))
          (escribir-celda! ref val)
          valor-unit))

      ;; 9. Procedimientos y aplicación (proc, apply)
      (proc-exp (ids tipos body)
        (cerradura ids body env))

      (apply-exp (rator rands)
        (let ((proc (value-of rator env))
              (args (map (lambda (e) (value-of e env)) rands)))
          (apply-procedure proc args)))

      ;; 10. Recursión mutua (letrec)
      (letrec-exp (ret-types proc-names arg-idss arg-typess proc-bodies letrec-body)
        (value-of letrec-body
                  (extender-ambiente-recursivo proc-names arg-idss proc-bodies env)))

      ;; 11. Registros: construcción (new) y acceso a campos (field)
      (new-record-exp (nombre-reg ids-campos exps-campos)
        (let ((decl (assq nombre-reg tabla-registros)))
          (if (not decl)
              (eopl:error 'new "El registro '~s' no ha sido declarado" nombre-reg)
              (let ((campos-esperados (cdr decl)))
                (validar-campos-instancia! nombre-reg campos-esperados ids-campos)
                (let ((vals (map (lambda (e) (value-of e env)) exps-campos)))
                  (un-registro nombre-reg (map cons ids-campos vals)))))))

      (field-exp (exp-reg nombre-campo)
        (let ((val-reg (value-of exp-reg env)))
          (extraer-campo-registro val-reg nombre-campo)))

      ;; 12. Transacciones: atomic y abort
      (atomic-exp (body id handler)
        (eval-atomic body id handler env))

      (abort-exp (e)
        (eval-abort e env))

      (else
       (eopl:error 'value-of "Expresión desconocida: ~s" exp))
      )))


;; Función auxiliar para aplicar clausuras
(define apply-procedure
  (lambda (proc args)
    (cases procval proc
      (cerradura (ids body saved-env)
        (if (= (length ids) (length args))
            (value-of body (extender-ambiente ids args saved-env))
            (eopl:error 'apply-procedure
                        "Número incorrecto de argumentos: esperaba ~s, recibió ~s"
                        (length ids) (length args))))
      (else
       (eopl:error 'apply-procedure "Se esperaba un procedimiento, se obtuvo: ~s" proc)))))

;; ==========================================================
;; Transacciones: atomic y abort
;; ==========================================================
;; El aborto viaja como una señal (lista etiquetada) que se entrega a la
;; continuación de escape del atomic más interno.
(define crear-senal-abort (lambda (msg) (list 'txlang-abort msg)))
(define senal-abort? (lambda (x) (and (pair? x) (eq? (car x) 'txlang-abort))))
(define mensaje-abort (lambda (s) (cadr s)))

;; Pila de continuaciones de escape: una por cada atomic abierto.
(define pila-escapes '())

;; eval-abort: expresion x ambiente -> nunca regresa
;; Propósito: evalúa el mensaje y salta al atomic más interno.
;; Error si el mensaje no es cadena o si no hay ningún atomic abierto.
(define eval-abort
  (lambda (e env)
    (let ((msg (value-of e env)))
      (cond ((not (string? msg))
             (eopl:error 'abort "abort espera una cadena, se obtuvo: ~s" msg))
            ((null? pila-escapes)
             (eopl:error 'abort "abort fuera de un bloque atomic: ~s" msg))
            (else ((car pila-escapes) (crear-senal-abort msg)))))))

;; eval-atomic: abre transacción y evalúa el cuerpo. Si termina bien confirma
;; y devuelve el valor del cuerpo; si aborta revierte y evalúa el manejador
;; con id ligado al mensaje (ya fuera de la transacción, así que un abort
;; dentro del manejador lo atrapa el atomic padre).
(define eval-atomic
  (lambda (body id handler env)
    (abrir-transaccion!)
    (let ((resultado
           (call-with-current-continuation
            (lambda (k)
              (set! pila-escapes (cons k pila-escapes))
              (let ((v (value-of body env)))
                (set! pila-escapes (cdr pila-escapes))
                v)))))
      (if (senal-abort? resultado)
          (begin
            (set! pila-escapes (cdr pila-escapes))
            (revertir-transaccion!)
            (value-of handler
                      (extender-ambiente (list id) (list (mensaje-abort resultado)) env)))
          (begin
            (confirmar-transaccion!)
            resultado)))))

>>>>>>> Stashed changes

;; Función auxiliar para evaluar ramas elif en orden
(define eval-elifs
  (lambda (tests thens else-exp env)
    (if (null? tests)
        (value-of else-exp env)
        (let ((val-test (value-of (car tests) env)))
          (if (not (boolean? val-test))
              (eopl:error 'value-of "La condición del elif debe evaluar a booleano, se obtuvo: ~s" val-test)
              (if val-test
                  (value-of (car thens) env)
                  (eval-elifs (cdr tests) (cdr thens) else-exp env)))))))
<<<<<<< Updated upstream
=======

;; Función auxiliar para verificar que no haya campos repetidos
(define validar-campos-duplicados!
  (lambda (nombre-reg ids contexto)
    (let loop ((resto ids))
      (if (not (null? resto))
          (if (memq (car resto) (cdr resto))
              (eopl:error contexto "El campo '~s' está duplicado en el registro '~s'"
                          (car resto) nombre-reg)
              (loop (cdr resto)))
          #t))))

;; Función auxiliar para validar que new traiga exactamente los campos declarados
(define validar-campos-instancia!
  (lambda (nombre-reg campos-esperados ids-dados)
    (validar-campos-duplicados! nombre-reg ids-dados 'new)
    ;; Verificar que no falte ningún campo declarado
    (for-each
     (lambda (esperado)
       (if (not (memq esperado ids-dados))
           (eopl:error 'new "Falta el campo '~s' al construir el registro '~s'"
                       esperado nombre-reg)
           #t))
     campos-esperados)
    ;; Verificar que no sobre ningún campo no declarado
    (for-each
     (lambda (dado)
       (if (not (memq dado campos-esperados))
           (eopl:error 'new "El campo '~s' no existe en la declaración del registro '~s'"
                       dado nombre-reg)
           #t))
     ids-dados)))

;; ==========================================================
;; Gestión de declaraciones de registros (record)
;; ==========================================================
;; Guarda pares (nombre-registro . (campo1 campo2 ...)) del programa actual
(define tabla-registros '())

;; registrar-declaraciones!: (list-of decl-registro) -> void
;; Propósito: procesa las declaraciones record al inicio del programa,
;; verifica que no haya registros ni campos duplicados en la declaración
;; y los guarda en tabla-registros.
(define registrar-declaraciones!
  (lambda (decls)
    (set! tabla-registros '())
    (for-each
     (lambda (decl)
       (cases decl-registro decl
         (una-decl-registro (nombre-reg ids-campos tipos-campos)
           (if (assq nombre-reg tabla-registros)
               (eopl:error 'record "El registro '~s' ya fue declarado previamente" nombre-reg)
               (begin
                 (validar-campos-duplicados! nombre-reg ids-campos 'record)
                 (set! tabla-registros
                       (cons (cons nombre-reg ids-campos) tabla-registros)))))))
     decls)))

;; eval-program: programa -> valor
;; Propósito: reinicia el almacén y la pila de escapes, registra los tipos de
;; registros declarados y evalúa la expresión principal.
(define eval-program
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls body)
        (inicializar-almacen!)
        (set! pila-escapes '())
        (registrar-declaraciones! decls)
        (value-of body (ambiente-vacio))))))
>>>>>>> Stashed changes
