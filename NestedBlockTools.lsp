;;---------------------=={ Extract Nested Block }==---------------------;;
;;                                                                      ;;
;;  This program allows the user to convert a nested block into a       ;;
;;  primary block inserted at the same position for each reference of   ;;
;;  the nested block, retaining the same scale, rotation, orientation   ;;
;;  and all other properties possessed by the original nested block.    ;;
;;                                                                      ;;
;;  Upon selection of a nested block, the program will convert all      ;;
;;  references of the nested block and then proceed to remove the       ;;
;;  nested block from the primary block definition in which it resides. ;;
;;                                                                      ;;
;;  The program is compatible with uniformly-scaled nested standard     ;;
;;  blocks, nested dynamic blocks & nested xrefs, nested to any depth.  ;;
;;                                                                      ;;
;;  However, the program is incompatible with blocks nested within      ;;
;;  dynamic blocks or xrefs, and the program will ignore                ;;
;;  non-uniformly-scaled block references.                              ;;
;;                                                                      ;;
;;----------------------------------------------------------------------;;
;;  Author:  Lee Mac, Copyright © 2013  -  www.lee-mac.com              ;;
;;----------------------------------------------------------------------;;
;;  Version 1.0    -    04-04-2012                                      ;;
;;                                                                      ;;
;;  - First release.                                                    ;;
;;----------------------------------------------------------------------;;
;;  Version 1.1    -    09-09-2013                                      ;;
;;                                                                      ;;
;;  - Program modified to prohibit selection of nested blocks residing  ;;
;;    on locked layers or blocks nested within dynamic blocks or xrefs. ;;
;;                                                                      ;;
;;  - Program will now ignore non-uniformly scaled block references     ;;
;;    without returning an error.                                       ;;
;;----------------------------------------------------------------------;;
;;  Version 1.2    -    19-05-2020                                      ;;
;;                                                                      ;;
;;  - Fixed bug causing program to crash during the process of          ;;
;;    obtaining all references of the parent block when encountering    ;;
;;    a block reference with an (102 . "{ACAD_REACTORS") entry pointing ;;
;;    to an associative dimension (DIMASSOC entity).                    ;;
;;----------------------------------------------------------------------;;
 
(defun c:enb ( / sel )
    (while
        (progn (setvar 'errno 0) (setq sel (nentselp "\nSelect nested block: "))
            (cond
                (   (= 7 (getvar 'errno))
                    (princ "\nMissed, try again.")
                )
                (   (null sel) nil)
                (   (null (cadr (setq sel (last sel))))
                    (princ "\nObject is not a nested block.")
                )
                (   (= 4 (logand 4 (cdr (assoc 70 (tblsearch "layer" (cdr (assoc 8 (entget (car sel)))))))))
                    (princ "\nThe selected block is on a locked layer.")
                )
                (   (vl-some 'enb:isxref (cdr sel))
                    (princ "\nThis program is not compatible with blocks nested within xrefs - sorry.")
                )
                (   (vl-some 'enb:isdynamic (cdr sel))
                    (princ "\nThis program is not compatible with blocks nested within dynamic blocks - sorry.")
                )
            )
        )
    )
    (if sel
        (progn
            (foreach lst (enb:getreferences (cdr (assoc 2 (entget (cadr sel)))))
                (apply
                   '(lambda ( mat vec / obj )
                        (foreach ent (cdr (reverse lst))
                            (apply
                                (function
                                    (lambda ( m v )
                                        (setq vec (mapcar '+ vec (mxv mat v))
                                              mat (mxm mat m)
                                        )
                                    )
                                )
                                (refgeom ent)
                            )
                        )
                        (if
                            (vl-catch-all-error-p
                                (vl-catch-all-apply 'vla-transformby
                                    (list (setq obj (enb:copy (car sel) (last lst)))
                                        (vlax-tmatrix
                                            (append
                                                (mapcar '(lambda ( m v ) (append m (list v))) mat vec)
                                               '((0.0 0.0 0.0 1.0))
                                            )
                                        )
                                    )
                                )
                            )
                            (vla-delete obj)
                        )
                    )
                    (refgeom (last lst))
                )
            )
            (vla-delete (vlax-ename->vla-object (car sel)))
            (vla-regen  (LM:acdoc) acactiveviewport)
        )
    )
    (princ)
)

(defun enb:copy ( ent par )
    (eval
        (list 'defun 'enb:copy '( ent par )
            (list 'car
                (list 'vlax-invoke (LM:acdoc) ''copyobjects '(list (vlax-ename->vla-object ent))
                    (if (vlax-method-applicable-p (LM:acdoc) 'objectidtoobject32)
                        (list 'vla-objectidtoobject32 (LM:acdoc) '(vla-get-ownerid32 (vlax-ename->vla-object par)))
                        (list 'vla-objectidtoobject   (LM:acdoc) '(vla-get-ownerid   (vlax-ename->vla-object par)))
                    )
                )
            )
        )
    )
    (enb:copy ent par)
)

(defun enb:getreferences ( blk / ent enx lst )
    (if (setq ent (tblobjname "block" blk))
        (foreach dxf (entget (cdr (assoc 330 (entget ent))))
            (if
                (and
                    (= 331 (car dxf))
                    (setq ent (cdr dxf))
                    (setq enx (entget ent))
                    (setq enx (entget (cdr (assoc 330 (reverse enx)))))
                )
                (if (wcmatch (strcase (setq blk (cdr (assoc 2 enx)))) "`**_SPACE")
                    (setq lst (cons (list ent) lst))
                    (setq lst (append (mapcar '(lambda ( l ) (cons ent l)) (enb:getreferences blk)) lst))
                )
            )
        )
    )
    lst
)

(defun enb:isxref ( ent )
    (= 4 (logand 4 (cdr (assoc 70 (tblsearch "block" (cdr (assoc 2 (entget ent))))))))
)

(defun enb:isdynamic ( ent / obj )
    (and (vlax-property-available-p (setq obj (vlax-ename->vla-object ent)) 'isdynamicblock)
         (= :vlax-true (vla-get-isdynamicblock obj))
    )
)

;; RefGeom (gile)
;; Returns a list whose first item is a 3x3 transformation matrix and
;; second item the object insertion point in its parent (xref, block or space)

(defun refgeom ( ent / ang enx mat ocs )
    (setq enx (entget ent)
          ang (cdr (assoc 050 enx))
          ocs (cdr (assoc 210 enx))
    )
    (list
        (setq mat
            (mxm
                (mapcar '(lambda ( v ) (trans v 0 ocs t))
                   '(
                        (1.0 0.0 0.0)
                        (0.0 1.0 0.0)
                        (0.0 0.0 1.0)
                    )
                )
                (mxm
                    (list
                        (list (cos ang) (- (sin ang)) 0.0)
                        (list (sin ang) (cos ang)     0.0)
                       '(0.0 0.0 1.0)
                    )
                    (list
                        (list (cdr (assoc 41 enx)) 0.0 0.0)
                        (list 0.0 (cdr (assoc 42 enx)) 0.0)
                        (list 0.0 0.0 (cdr (assoc 43 enx)))
                    )
                )
            )
        )
        (mapcar '- (trans (cdr (assoc 10 enx)) ocs 0)
            (mxv mat (cdr (assoc 10 (tblsearch "block" (cdr (assoc 2 enx))))))
        )
    )
)

;; Matrix Transpose  -  Doug Wilson
;; Args: m - nxn matrix

(defun trp ( m )
    (apply 'mapcar (cons 'list m))
)

;; Matrix x Matrix  -  Vladimir Nesterovsky
;; Args: m,n - nxn matrices

(defun mxm ( m n )
    ((lambda ( a ) (mapcar '(lambda ( r ) (mxv a r)) m)) (trp n))
)

;; Matrix x Vector  -  Vladimir Nesterovsky
;; Args: m - nxn matrix, v - vector in R^n

(defun mxv ( m v )
    (mapcar '(lambda ( r ) (apply '+ (mapcar '* r v))) m)
)

;; Active Document  -  Lee Mac
;; Returns the VLA Active Document Object

(defun LM:acdoc nil
    (eval (list 'defun 'LM:acdoc 'nil (vla-get-activedocument (vlax-get-acad-object))))
    (LM:acdoc)
)

;;----------------------------------------------------------------------;;
;; RNB - Remove Nested Block
;; Deletes the picked nested block from its parent block definition
;; (no copies are made). Uses the same selection logic as ENB.
;;----------------------------------------------------------------------;;

(defun c:rnb ( / sel )
    (while
        (progn (setvar 'errno 0) (setq sel (nentselp "\nSelect nested block to remove: "))
            (cond
                (   (= 7 (getvar 'errno))
                    (princ "\nMissed, try again.")
                )
                (   (null sel) nil)
                (   (null (cadr (setq sel (last sel))))
                    (princ "\nObject is not a nested block.")
                )
                (   (= 4 (logand 4 (cdr (assoc 70 (tblsearch "layer" (cdr (assoc 8 (entget (car sel)))))))))
                    (princ "\nThe selected block is on a locked layer.")
                )
                (   (vl-some 'enb:isxref (cdr sel))
                    (princ "\nThis program is not compatible with blocks nested within xrefs - sorry.")
                )
                (   (vl-some 'enb:isdynamic (cdr sel))
                    (princ "\nThis program is not compatible with blocks nested within dynamic blocks - sorry.")
                )
            )
        )
    )
    (if sel
        (progn
            (princ
                (strcat "\nRemoving \"" (cdr (assoc 2 (entget (car sel))))
                        "\" from parent block \"" (cdr (assoc 2 (entget (cadr sel)))) "\"."
                )
            )
            (vla-delete (vlax-ename->vla-object (car sel)))
            (vla-regen  (LM:acdoc) acactiveviewport)
        )
    )
    (princ)
)

;;----------------------------------------------------------------------;;
;; RNE - Remove Nested Element
;; Deletes the picked drawing element (line, polyline, arc, circle,
;; hatch, text, ...) from the block definition that contains it.
;; Same selection logic as ENB / RNB. Repeats until Enter is pressed.
;;----------------------------------------------------------------------;;

(defun c:rne ( / sel ent par )
    (while
        (progn (setvar 'errno 0) (setq sel (nentselp "\nSelect element to remove from its block <exit>: "))
            (cond
                (   (= 7 (getvar 'errno))
                    (princ "\nMissed, try again.")
                )
                (   (null sel) nil)
                (   (null (last sel))
                    (princ "\nObject is not inside a block.")
                    (setq sel nil)
                    T
                )
                (   (= 4 (logand 4 (cdr (assoc 70 (tblsearch "layer" (cdr (assoc 8 (entget (car sel)))))))))
                    (princ "\nThe selected object is on a locked layer.")
                )
                (   (vl-some 'enb:isxref (last sel))
                    (princ "\nThis program is not compatible with objects within xrefs - sorry.")
                )
                (   (vl-some 'enb:isdynamic (last sel))
                    (princ "\nThis program is not compatible with objects within dynamic blocks - sorry.")
                )
                (   t
                    (setq ent (car sel)
                          par (car (last sel))
                    )
                    (princ
                        (strcat "\nRemoving " (cdr (assoc 0 (entget ent)))
                                " from block \"" (cdr (assoc 2 (entget par))) "\"."
                        )
                    )
                    (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object ent))))
                        (princ "\nCould not delete the object.")
                        (vla-regen (LM:acdoc) acactiveviewport)
                    )
                    T
                )
            )
        )
    )
    (princ)
)

;;----------------------------------------------------------------------;;

(vl-load-com)
(princ
    (strcat
        "\n:: ExtractNestedBlock.lsp | Version 1.2 | \\U+00A9 Lee Mac "
        (menucmd "m=$(edtime,0,yyyy)")
        " www.lee-mac.com ::"
        "\n:: Type \"ENB\" (extract), \"RNB\" (remove block), \"RNE\" (remove element), \"NBCOPY\" (copy) ::"
    )
)
(princ)

;;----------------------------------------------------------------------;;
;;                             End of File                              ;;
;;----------------------------------------------------------------------;;
;;----------------------------------------------------------------------;;
;;  NBCOPY  -  Nested Block Copy (merged)                               ;;
;;----------------------------------------------------------------------;;

;;; ===========================================================================
;;; NBCOPY  -  Nested Block Copy
;;;
;;; Works like NCOPY, but copies the deepest block reference that contains
;;; the object you pick, instead of the picked object itself.
;;;
;;;   - Pick any object (line, arc, hatch, ...) that lives inside the block
;;;     you want. The block reference that directly contains that object
;;;     (the deepest level) is copied into the current space, with its
;;;     position, rotation, scale and mirroring as you see it on screen.
;;;   - Dynamic blocks keep their dynamic properties (visibility state,
;;;     stretch values, flips, ...), because the reference is cloned with
;;;     CopyObjects rather than rebuilt from DXF data.
;;;   - Attributes are copied with the block.
;;;   - After each copy: pick a base point and a second point to move it,
;;;     or press Enter to leave it in place.
;;;
;;; Command: NBCOPY
;;;
;;; Limits:
;;;   - Blocks inside external references (xrefs) cannot be copied this way.
;;;   - If a parent block is non-uniformly scaled (e.g. X=2, Y=1) AutoCAD may
;;;     refuse to transform the copy; you will get a message in that case.
;;; ===========================================================================

(vl-load-com)

;; 3x3 / 4x4 matrix x matrix
(defun nbc:mxm (m q)
  (mapcar '(lambda (r) (nbc:mxv (apply 'mapcar (cons 'list q)) r)) m)
)

;; matrix x vector
(defun nbc:mxv (m v)
  (mapcar '(lambda (r) (apply '+ (mapcar '* r v))) m)
)

(defun nbc:identity4 ()
  '((1. 0. 0. 0.) (0. 1. 0. 0.) (0. 0. 1. 0.) (0. 0. 0. 1.))
)

;; Transformation of a block reference: block definition coords -> coords
;; of the space/block that owns the reference. Returns (3x3-matrix vector).
(defun nbc:refgeom (ent / ang enx mat ocs)
  (setq enx (entget ent)
        ang (cdr (assoc 50 enx))
        ocs (cdr (assoc 210 enx))
  )
  (list
    (setq mat
      (nbc:mxm
        (mapcar '(lambda (v) (trans v 0 ocs t))
                '((1. 0. 0.) (0. 1. 0.) (0. 0. 1.))
        )
        (nbc:mxm
          (list (list (cos ang) (- (sin ang)) 0.)
                (list (sin ang) (cos ang) 0.)
                '(0. 0. 1.)
          )
          (list (list (cdr (assoc 41 enx)) 0. 0.)
                (list 0. (cdr (assoc 42 enx)) 0.)
                (list 0. 0. (cdr (assoc 43 enx)))
          )
        )
      )
    )
    (mapcar '-
            (trans (cdr (assoc 10 enx)) ocs 0)
            (nbc:mxv mat
                     (cdr (assoc 10 (entget (tblobjname "block" (cdr (assoc 2 enx))))))
            )
    )
  )
)

;; Same as above but as a 4x4 matrix usable with vla-TransformBy
(defun nbc:refmatrix (ent / g)
  (setq g (nbc:refgeom ent))
  (append
    (mapcar '(lambda (r v) (append r (list v))) (car g) (cadr g))
    '((0. 0. 0. 1.))
  )
)

;; T if the block reference is an xref (or the call fails)
(defun nbc:isxref (ent / doc obj r)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq r
    (vl-catch-all-apply
      '(lambda ()
         (setq obj (vlax-ename->vla-object ent))
         (= :vlax-true
            (vla-get-IsXRef (vla-item (vla-get-Blocks doc) (vla-get-Name obj)))
         )
       )
    )
  )
  (if (vl-catch-all-error-p r) t r)
)

(defun c:NBCOPY (/ *error* doc sel ent enx chain inner parents mat
                   space obj arr res new base nm ok)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*")))
      (princ (strcat "\nError: " msg))
    )
    (vla-EndUndoMark doc)
    (princ)
  )

  (vla-StartUndoMark doc)

  (while (setq sel (nentselp "\nSelect an object inside the nested block <exit>: "))
    (setq ent   (car sel)
          enx   (entget ent)
          chain (cadddr sel)
          ok    t
    )

    ;; Picking an attribute: make sure its owning block reference is in the chain
    (if (= "ATTRIB" (cdr (assoc 0 enx)))
      (if (not (equal (car chain) (cdr (assoc 330 enx))))
        (setq chain (cons (cdr (assoc 330 enx)) chain))
      )
    )

    (cond
      ((null chain)
       (princ "\nThat object is not inside a block.")
       (setq ok nil)
      )
      ((vl-some 'nbc:isxref chain)
       (princ "\nBlocks inside an xref are not supported.")
       (setq ok nil)
      )
    )

    (if ok
      (progn
        ;; chain = (innermost ... outermost)
        (setq inner   (car chain)
              parents (cdr chain)
              mat     (nbc:identity4)
        )
        ;; Transformation of the parent levels -> WCS
        (foreach e parents
          (setq mat (nbc:mxm (nbc:refmatrix e) mat))
        )

        ;; Target space = owner of the outermost reference (model or layout)
        (setq space (vla-ObjectIDToObject doc
                      (vla-get-OwnerID (vlax-ename->vla-object (last chain)))
                    )
              obj   (vlax-ename->vla-object inner)
              arr   (vlax-make-safearray vlax-vbObject '(0 . 0))
        )
        (vlax-safearray-fill arr (list obj))

        (setq res (vl-catch-all-apply 'vla-CopyObjects
                                      (list doc arr space)))
        (if (vl-catch-all-error-p res)
          (princ (strcat "\nCould not copy the block: "
                         (vl-catch-all-error-message res)))
          (progn
            (setq new (car (vlax-safearray->list (vlax-variant-value res))))
            (if parents
              (setq res (vl-catch-all-apply 'vla-TransformBy
                                            (list new (vlax-tmatrix mat))))
              (setq res nil)
            )
            (if (vl-catch-all-error-p res)
              (progn
                (vla-Delete new)
                (princ (strcat "\nCould not place the copy (parent block is "
                               "probably non-uniformly scaled): "
                               (vl-catch-all-error-message res)))
              )
              (progn
                (setq nm (vl-catch-all-apply 'vla-get-EffectiveName (list new)))
                (if (vl-catch-all-error-p nm) (setq nm (vla-get-Name new)))
                (princ (strcat "\nCopied block \"" nm "\"."))
                (initget 0)
                (if (setq base (getpoint "\nSpecify base point <leave in place>: "))
                  (command "_.MOVE" (vlax-vla-object->ename new) "" "_non" base pause)
                )
              )
            )
          )
        )
      )
    )
  )

  (vla-EndUndoMark doc)
  (princ)
)

(princ "\nNBCOPY loaded. Type NBCOPY to copy a nested block.")
(princ)
