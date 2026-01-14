;;; water_riser.lsp
;;; AutoCAD AutoLISP tool to generate cold water riser diagram from 2D plan
;;; Commands: WATERRISER, WATERRISERSETTINGS

(vl-load-com)

;; -----------------------------
;; Global settings
;; -----------------------------
(setq *wr:settings*
      (list
       (cons 'tolerance 1.0)
       (cons 'layer-include '("WATER" "COLD" "PIP"))
       (cons 'layer-exclude '("HOT" "DRAIN" "SAN"))
       (cons 'source-blocks '("WATER_IN" "METER" "WATER_ENTRY"))
       (cons 'fixture-map
             (list
              (cons "WC" "TOILET")
              (cons "TOILET" "TOILET")
              (cons "LAV" "LAVATORY")
              (cons "SINK" "SINK")
              (cons "KITCHEN_SINK" "KITCHEN SINK")
              (cons "SHOWER" "SHOWER")
              (cons "WASHER" "WASHER")
              (cons "DISHWASHER" "DISHWASHER")
              (cons "URINAL" "URINAL")
              (cons "BIDET" "BIDET")
              (cons "TUB" "TUB"))))
       (cons 'riser-layer "RISER")
       (cons 'debug-layer "RISER_DEBUG")
       (cons 'spacing 300.0)
       (cons 'text-height 120.0)
       (cons 'debug nil)))

;; -----------------------------
;; Utility functions
;; -----------------------------
(defun wr:get-setting (key / val)
  (setq val (cdr (assoc key *wr:settings*)))
  val)

(defun wr:set-setting (key val)
  (setq *wr:settings* (subst (cons key val) (assoc key *wr:settings*) *wr:settings*))
  val)

(defun wr:str-up (s)
  (if s (strcase s) ""))

(defun wr:layer-ok-p (lay / inc exc ok)
  (setq inc (wr:get-setting 'layer-include))
  (setq exc (wr:get-setting 'layer-exclude))
  (setq ok nil)
  (if lay
    (progn
      (foreach k inc
        (if (wcmatch (wr:str-up lay) (strcat "*" (wr:str-up k) "*"))
          (setq ok T)))
      (foreach k exc
        (if (wcmatch (wr:str-up lay) (strcat "*" (wr:str-up k) "*"))
          (setq ok nil)))))
  ok)

(defun wr:pt-dist (p1 p2)
  (distance p1 p2))

(defun wr:pt-eq (p1 p2 tol)
  (<= (wr:pt-dist p1 p2) tol))

(defun wr:make-layer (name / doc layers)
  (if (not (tblsearch "LAYER" name))
    (progn
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (setq layers (vla-get-Layers doc))
      (vla-add layers name)))
  name)

(defun wr:ent-layer (ename)
  (cdr (assoc 8 (entget ename))))

(defun wr:block-name (ename / data)
  (setq data (entget ename))
  (wr:str-up (cdr (assoc 2 data))))

(defun wr:insert-attrs (ename / elist att tag val out)
  (setq out '())
  (setq att (entnext ename))
  (while att
    (setq elist (entget att))
    (if (= (cdr (assoc 0 elist)) "ATTRIB")
      (progn
        (setq tag (wr:str-up (cdr (assoc 2 elist))))
        (setq val (cdr (assoc 1 elist)))
        (setq out (cons (cons tag val) out))))
    (setq att (entnext att)))
  out)

(defun wr:nearest-point-on-seg (pt a b / ap ab t proj)
  (setq ap (mapcar '- pt a))
  (setq ab (mapcar '- b a))
  (setq t (/ (apply '+ (mapcar '* ap ab))
             (max 1e-9 (apply '+ (mapcar '* ab ab)))))
  (cond
    ((< t 0.0) a)
    ((> t 1.0) b)
    (T (mapcar '+ a (mapcar '(lambda (x) (* x t)) ab)))))

(defun wr:seg-dist (pt a b)
  (distance pt (wr:nearest-point-on-seg pt a b)))

(defun wr:format-label (idx type tag flow / parts)
  (setq parts (list (itoa idx) ") " type))
  (if (and tag (/= tag "")) (setq parts (append parts (list " - " tag))))
  (if (and flow (/= flow "")) (setq parts (append parts (list " - " flow))))
  (apply 'strcat parts))

;; -----------------------------
;; Entity collection
;; -----------------------------
(defun wr:collect-pipes (/ ss i en ed typ lay segs)
  (setq segs '())
  (setq ss (ssget "X" '((0 . "LINE,LWPOLYLINE"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i))
        (setq ed (entget en))
        (setq typ (cdr (assoc 0 ed)))
        (setq lay (cdr (assoc 8 ed)))
        (if (wr:layer-ok-p lay)
          (cond
            ((= typ "LINE")
             (setq segs (cons (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))) segs)))
            ((= typ "LWPOLYLINE")
             (setq segs (append (wr:lwpoly->segs en) segs)))))
        (setq i (1+ i)))))
  segs)

(defun wr:lwpoly->segs (ename / obj endp i p1 p2 out)
  (setq out '())
  (setq obj (vlax-ename->vla-object ename))
  (setq endp (fix (vlax-curve-getEndParam obj)))
  (setq i 0)
  (while (< i endp)
    (setq p1 (vlax-curve-getPointAtParam obj i))
    (setq p2 (vlax-curve-getPointAtParam obj (1+ i)))
    (setq out (cons (list p1 p2) out))
    (setq i (1+ i)))
  out)

(defun wr:collect-consumers (/ ss i en lay bname fmap label attrs tag flow out)
  (setq out '())
  (setq fmap (wr:get-setting 'fixture-map))
  (setq ss (ssget "X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i))
        (setq lay (wr:ent-layer en))
        (if (wr:layer-ok-p lay)
          (progn
            (setq bname (wr:block-name en))
            (setq label (cdr (assoc bname fmap)))
            (if label
              (progn
                (setq attrs (wr:insert-attrs en))
                (setq tag (cdr (assoc "TAG" attrs)))
                (setq flow (cdr (assoc "FLOW" attrs)))
                (setq out (cons (list en label tag flow) out))))))
        (setq i (1+ i)))))
  out)

(defun wr:find-source (/ ss i en bname src)
  (setq src nil)
  (setq ss (ssget "X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (while (and (< i (sslength ss)) (not src))
        (setq en (ssname ss i))
        (setq bname (wr:block-name en))
        (if (member bname (mapcar 'wr:str-up (wr:get-setting 'source-blocks)))
          (setq src en))
        (setq i (1+ i)))))
  src)

;; -----------------------------
;; Graph building
;; -----------------------------
(defun wr:node-id (pt nodes tol / hit)
  (setq hit (vl-some (function (lambda (n) (if (wr:pt-eq pt (cadr n) tol) n))) nodes))
  (if hit
    (car hit)
    nil))

(defun wr:add-node (pt nodes tol / id)
  (setq id (wr:node-id pt nodes tol))
  (if id
    (list nodes id)
    (list (append nodes (list (list (1+ (length nodes)) pt))) (1+ (length nodes)))))

(defun wr:build-graph (segs tol / nodes edges item a b res)
  (setq nodes '())
  (setq edges '())
  (foreach item segs
    (setq a (car item))
    (setq b (cadr item))
    (setq res (wr:add-node a nodes tol))
    (setq nodes (car res))
    (setq na (cadr res))
    (setq res (wr:add-node b nodes tol))
    (setq nodes (car res))
    (setq nb (cadr res))
    (setq edges (cons (list na nb (distance a b)) edges)))
  (list nodes edges))

(defun wr:node-pt (id nodes)
  (cadr (assoc id (mapcar '(lambda (n) (cons (car n) (cadr n))) nodes))))

(defun wr:attach-consumers (consumers nodes segs tol / out item en label tag flow ipt npt nid)
  (setq out '())
  (foreach item consumers
    (setq en (nth 0 item))
    (setq label (nth 1 item))
    (setq tag (nth 2 item))
    (setq flow (nth 3 item))
    (setq ipt (cdr (assoc 10 (entget en))))
    (setq nid (wr:node-id ipt nodes tol))
    (if (not nid)
      (setq nid (wr:nearest-node-from-segs ipt nodes segs tol)))
    (if nid
      (setq out (cons (list en label tag flow nid ipt) out))))
  out)

(defun wr:nearest-node-from-segs (pt nodes segs tol / best bestd item a b np nid)
  (setq best nil)
  (setq bestd 1e99)
  (foreach item segs
    (setq a (car item))
    (setq b (cadr item))
    (setq np (wr:nearest-point-on-seg pt a b))
    (if (< (distance pt np) bestd)
      (progn
        (setq bestd (distance pt np))
        (setq best np))))
  (if (and best (<= bestd tol))
    (wr:node-id best nodes tol)
    nil))

;; -----------------------------
;; Traversal (Dijkstra)
;; -----------------------------
(defun wr:build-adj (edges / adj)
  (setq adj '())
  (foreach e edges
    (setq a (nth 0 e))
    (setq b (nth 1 e))
    (setq w (nth 2 e))
    (setq adj (wr:add-adj adj a b w))
    (setq adj (wr:add-adj adj b a w)))
  adj)

(defun wr:add-adj (adj a b w / entry)
  (setq entry (assoc a adj))
  (if entry
    (subst (cons a (cons (list b w) (cdr entry))) entry adj)
    (cons (cons a (list (list b w))) adj)))

(defun wr:dijkstra (nodes edges source / dist visited adj current)
  (setq dist '())
  (setq visited '())
  (setq adj (wr:build-adj edges))
  (foreach n nodes
    (setq dist (cons (cons (car n) 1e99) dist)))
  (setq dist (subst (cons source 0.0) (assoc source dist) dist))
  (while (< (length visited) (length nodes))
    (setq current (wr:next-unvisited dist visited))
    (if (not current)
      (progn (setq visited (append visited (list -1))))
      (progn
        (setq visited (append visited (list current)))
        (foreach nb (cdr (assoc current adj))
          (setq dist (wr:relax dist current (car nb) (cadr nb)))))))
  dist)

(defun wr:next-unvisited (dist visited / best bestd item)
  (setq best nil)
  (setq bestd 1e99)
  (foreach item dist
    (if (and (not (member (car item) visited)) (< (cdr item) bestd))
      (progn
        (setq best (car item))
        (setq bestd (cdr item)))))
  best)

(defun wr:relax (dist a b w / da db)
  (setq da (cdr (assoc a dist)))
  (setq db (cdr (assoc b dist)))
  (if (< (+ da w) db)
    (subst (cons b (+ da w)) (assoc b dist) dist)
    dist))

(defun wr:sort-consumers (consumers dist nodes sourcept / decorated sorted)
  (setq decorated
        (mapcar
         (function
          (lambda (c)
            (list c
                  (cdr (assoc (nth 4 c) dist))
                  (angle sourcept (wr:node-pt (nth 4 c) nodes))
                  (car (wr:node-pt (nth 4 c) nodes))
                  (cadr (wr:node-pt (nth 4 c) nodes)))))
         consumers))
  (setq sorted (vl-sort decorated 'wr:consumer-compare))
  (mapcar 'car sorted))

(defun wr:consumer-compare (a b)
  (cond
    ((< (nth 1 a) (nth 1 b)) T)
    ((> (nth 1 a) (nth 1 b)) nil)
    ((< (nth 2 a) (nth 2 b)) T)
    ((> (nth 2 a) (nth 2 b)) nil)
    ((< (nth 3 a) (nth 3 b)) T)
    ((> (nth 3 a) (nth 3 b)) nil)
    (T (< (nth 4 a) (nth 4 b)))))

;; -----------------------------
;; Drawing
;; -----------------------------
(defun wr:draw-riser (base consumers / spacing tht layer i x y p1 p2 txt)
  (setq spacing (wr:get-setting 'spacing))
  (setq tht (wr:get-setting 'text-height))
  (setq layer (wr:get-setting 'riser-layer))
  (wr:make-layer layer)
  (setvar "CLAYER" layer)
  (setq x (car base))
  (setq y (cadr base))
  (command "_.LINE" (list x y 0) (list x (+ y (* spacing (length consumers))) 0) "")
  (setq i 1)
  (foreach c consumers
    (setq p1 (list x (+ y (* spacing (1- i))) 0))
    (setq p2 (list (+ x (* spacing 1.5)) (+ y (* spacing (1- i))) 0))
    (command "_.LINE" p1 p2 "")
    (setq txt (wr:format-label i (nth 1 c) (nth 2 c) (nth 3 c)))
    (command "_.TEXT" "J" "ML" (list (+ (car p2) 50) (cadr p2) 0) tht 0 txt)
    (setq i (1+ i))))

(defun wr:draw-summary (base consumers / x y tht layer counts item label)
  (setq tht (wr:get-setting 'text-height))
  (setq layer (wr:get-setting 'riser-layer))
  (wr:make-layer layer)
  (setvar "CLAYER" layer)
  (setq x (+ (car base) (* (wr:get-setting 'spacing) 2.5)))
  (setq y (+ (cadr base) (* (wr:get-setting 'spacing) (length consumers))))
  (command "_.TEXT" "J" "ML" (list x y 0) tht 0 "Summary")
  (setq counts (wr:count-types consumers))
  (setq y (- y (* tht 1.5)))
  (foreach item counts
    (setq label (strcat (car item) ": " (itoa (cdr item))))
    (command "_.TEXT" "J" "ML" (list x y 0) tht 0 label)
    (setq y (- y (* tht 1.2)))))

(defun wr:count-types (consumers / out item key hit)
  (setq out '())
  (foreach item consumers
    (setq key (nth 1 item))
    (setq hit (assoc key out))
    (if hit
      (setq out (subst (cons key (1+ (cdr hit))) hit out))
      (setq out (cons (cons key 1) out))))
  out)

(defun wr:draw-debug (nodes / layer)
  (if (wr:get-setting 'debug)
    (progn
      (setq layer (wr:get-setting 'debug-layer))
      (wr:make-layer layer)
      (setvar "CLAYER" layer)
      (foreach n nodes
        (command "_.CIRCLE" (cadr n) (/ (wr:get-setting 'tolerance) 2.0))))))

;; -----------------------------
;; Settings command
;; -----------------------------
(defun c:WATERRISERSETTINGS (/ tol sp debug)
  (setq tol (getreal (strcat "Tolerance <" (rtos (wr:get-setting 'tolerance) 2 3) ">: ")))
  (if tol (wr:set-setting 'tolerance tol))
  (setq sp (getreal (strcat "Riser spacing <" (rtos (wr:get-setting 'spacing) 2 2) ">: ")))
  (if sp (wr:set-setting 'spacing sp))
  (setq debug (getkword "Debug nodes? [Yes/No] <No>: "))
  (if (= debug "Yes") (wr:set-setting 'debug T) (wr:set-setting 'debug nil))
  (princ "\nSettings updated."))

;; -----------------------------
;; Main command
;; -----------------------------
(defun c:WATERRISER (/ tol segs consumers src srcpt graph nodes edges dist attached ordered base)
  (setq tol (wr:get-setting 'tolerance))
  (setq segs (wr:collect-pipes))
  (setq consumers (wr:collect-consumers))
  (setq src (wr:find-source))
  (if src
    (setq srcpt (cdr (assoc 10 (entget src))))
    (progn
      (prompt "\nSelect source point on pipe or a source block: ")
      (setq srcpt (getpoint))
      (if (not srcpt)
        (progn (prompt "\nNo source specified.") (exit)))))
  (setq graph (wr:build-graph segs tol))
  (setq nodes (car graph))
  (setq edges (cadr graph))
  (setq srcid (wr:node-id srcpt nodes tol))
  (if (not srcid)
    (setq srcid (wr:nearest-node-from-segs srcpt nodes segs tol)))
  (if (not srcid)
    (progn (prompt "\nSource is not connected to pipe network within tolerance.") (exit)))
  (setq dist (wr:dijkstra nodes edges srcid))
  (setq attached (wr:attach-consumers consumers nodes segs tol))
  (setq ordered (wr:sort-consumers attached dist nodes srcpt))
  (prompt (strcat "\nPipes: " (itoa (length segs))
                  ", Nodes: " (itoa (length nodes))
                  ", Consumers: " (itoa (length attached))))
  (prompt "\nOrdered fixtures: ")
  (foreach c ordered
    (prompt (strcat "\n - " (nth 1 c) (if (nth 2 c) (strcat " (" (nth 2 c) ")") ""))))
  (setq base (getpoint "\nPick base point for riser diagram: "))
  (if base
    (progn
      (wr:draw-riser base ordered)
      (wr:draw-summary base ordered)
      (wr:draw-debug nodes)
      (prompt "\nRiser diagram created."))
    (prompt "\nNo base point selected."))
  (princ))

;; -----------------------------
;; Error handler
;; -----------------------------
(defun wr:error (msg)
  (if msg (prompt (strcat "\nError: " msg)))
  (princ))

(setq *error* wr:error)

(princ "\nWATERRISER loaded. Type WATERRISER to run.")
(princ)

