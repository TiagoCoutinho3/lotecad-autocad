;;; LOTESALINHAR.LSP
;;; Gera uma polilinha de contorno para cada lote clicado, alinha o lado
;;; mais proximo da horizontal usando a menor rotacao e organiza as copias
;;; em uma faixa no Model. O desenho original nao e alterado.
;;;
;;; Comando: LOTESALINHAR
;;; Requisito: AutoCAD completo com AutoLISP/Visual LISP.
;;; Limite desta primeira versao: gera apenas o contorno fechado do lote.
;;; Textos, cotas, hachuras e simbolos nao sao copiados.

(vl-load-com)

(defun la:pt3 (p)
  (list (car p) (cadr p) (if (caddr p) (caddr p) 0.0))
)

(defun la:getbox (en / obj mn mx)
  (setq obj (vlax-ename->vla-object en))
  (vla-getboundingbox obj 'mn 'mx)
  (list
    (vlax-safearray->list (vlax-variant-value mn))
    (vlax-safearray->list (vlax-variant-value mx))
  )
)

(defun la:best-rotation (en / endp i p1 p2 a best bestabs)
  ;; Retorna o angulo em radianos que deve ser aplicado para alinhar
  ;; horizontalmente o segmento cuja inclinacao absoluta e menor.
  (setq endp (fix (vlax-curve-getEndParam en)))
  (setq i 0 best nil bestabs nil)
  (while (< i endp)
    (setq p1 (vlax-curve-getPointAtParam en i))
    (setq p2 (vlax-curve-getPointAtParam en (+ i 1)))
    (if (and p1 p2 (> (distance p1 p2) 1e-8))
      (progn
        (setq a (angle p1 p2))
        ;; Normaliza a orientacao da aresta para [-90, +90] graus.
        (while (> a (/ pi 2.0)) (setq a (- a pi)))
        (while (< a (- (/ pi 2.0))) (setq a (+ a pi)))
        (if (or (null bestabs) (< (abs a) bestabs))
          (progn (setq best a) (setq bestabs (abs a)))
        )
      )
    )
    (setq i (1+ i))
  )
  (if best (- best) 0.0)
)

(defun c:LOTESALINHAR (/ *error* oldcmdecho oldosmode oldlayer
                         base gap seed nextpt en prev rot box mn mx dest width count
                         rad2deg)

  (defun *error* (msg)
    (if oldcmdecho (setvar "CMDECHO" oldcmdecho))
    (if oldosmode (setvar "OSMODE" oldosmode))
    (if oldlayer (setvar "CLAYER" oldlayer))
    (if (and msg
             (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (prompt (strcat "\nErro: " msg))
    )
    (princ)
  )

  (setq oldcmdecho (getvar "CMDECHO"))
  (setq oldosmode (getvar "OSMODE"))
  (setq oldlayer (getvar "CLAYER"))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0)

  (prompt "\nLOTESALINHAR - clique dentro de cada lote para gerar seu contorno.")
  (setq base (getpoint "\nPonto inicial para organizar os lotes detalhados: "))
  (if (null base) (progn (*error* "Cancelado") (exit)))

  (setq gap (getdist "\nEspacamento entre lotes <5>: "))
  (if (null gap) (setq gap 5.0))

  ;; Cria/ativa uma camada propria para os contornos gerados.
  (if (not (tblsearch "LAYER" "LOTES-DETALHADOS"))
    (command "_.-LAYER" "_M" "LOTES-DETALHADOS" "")
  )
  (setvar "CLAYER" "LOTES-DETALHADOS")

  (setq nextpt (la:pt3 base))
  (setq count 0)
  (setq rad2deg (/ 180.0 pi))

  (while
    (setq seed (getpoint "\nClique dentro do proximo lote <Enter para terminar>: "))
    (progn
      ;; BPOLY cria uma polilinha fechada a partir do ponto interno.
      ;; Compara entlast antes/depois para nao reutilizar entidade anterior.
      (setq prev (entlast))
      (command "_.BPOLY" seed "")
      (setq en (entlast))
      (if (eq en prev) (setq en nil))

      (if (and en
               (member (cdr (assoc 0 (entget en))) '("LWPOLYLINE" "POLYLINE"))
               (= 1 (logand 1 (cdr (assoc 70 (entget en))))))
        (progn
          (setq rot (la:best-rotation en))
          (setq box (la:getbox en))
          (setq mn (car box))
          (setq mx (cadr box))
          (setq base (list (/ (+ (car mn) (car mx)) 2.0)
                           (/ (+ (cadr mn) (cadr mx)) 2.0)
                           (if (caddr mn) (caddr mn) 0.0)))
          ;; Aplica a menor rotacao necessaria para nivelar a aresta escolhida.
          (if (> (abs rot) 1e-8)
            (command "_.ROTATE" en "" base (* rot rad2deg))
          )
          ;; Recalcula a caixa e move o canto inferior esquerdo para a faixa.
          (setq box (la:getbox en))
          (setq mn (car box))
          (setq mx (cadr box))
          (setq dest (list (car nextpt) (cadr nextpt) (if (caddr mn) (caddr mn) 0.0)))
          (command "_.MOVE" en "" mn dest)
          (setq width (- (car mx) (car mn)))
          (setq nextpt (list (+ (car nextpt) width gap)
                             (cadr nextpt)
                             (if (caddr nextpt) (caddr nextpt) 0.0)))
          (setq count (1+ count))
          (prompt (strcat "\nLote " (itoa count) " processado."))
        )
        (prompt "\nNao foi criada uma polilinha fechada. Verifique se o clique ficou dentro do lote e se o contorno esta fechado.")
      )
    )
  )

  (setvar "CMDECHO" oldcmdecho)
  (setvar "OSMODE" oldosmode)
  (setvar "CLAYER" oldlayer)
  (prompt (strcat "\nConcluido. Contornos gerados: " (itoa count)
                  ". Originais preservados."))
  (princ)
)

(princ "\nRotina carregada. Digite LOTESALINHAR para iniciar.")
(princ)
