(in-package #:ui-spec.drops)

;;; Drops on one ui-protocol run, as one DEFSPEC. Source of truth: cl-stack
;;; docs/capabilities/ui.md, "Drops: the source, and a dropped text (0.23.0)" (its
;;; table is cited as row <n>), "Drag and drop (O16)", "Access per view" (V9, V26)
;;; and UD's event rules.
;;;
;;; The tree: two cards that can be dragged, card 1 on the shelf and card 2 on the
;;; desk, and a bin, node 3, that takes drops and can be dragged too. The bin is on
;;; the desk or in the vault; it keeps its handle when it moves (a run key). A
;;; remount is another node in the same place. A handle is a birth, 1, 2, ...
;;;
;;; The senders: view 1 shows everything and may drop on the desk only. View 2 shows
;;; the desk, card 1 never, and may drop anywhere. Sender 0 is the display, 3 an
;;; agent. The program has a rule about drops or none (RULED): a card that is
;;; switched off is not dropped.
;;;
;;; A drop has a payload, CARD, and FROM, the node it names as its source: 0 none,
;;; 4 something outside the program. A view may name any node, also one it does not
;;; show: no honest view does, and the run may not rely on it.
;;;
;;; The model has what is built and published. ui-protocol#112 asks whether a drop
;;; that names no source should be refused in every program: here it is applied where
;;; the program has no rule about drops, as in 0.23.0. An applied drop changes
;;; nothing in the tree; TAKEN is what the program heard.
;;;
;;; Left out: positions and keys, files and texts dropped on a window, resends and
;;; the watermark (UI-RUN-MODEL, UI-WIRE-MODEL), secrets.

(defparameter *invariants*
  '(rules-need-a-source source-drags-the-payload locked-stays not-on-itself source-is-mounted
    source-was-sent target-is-shown access-when-it-lands kept-commits-only)
  "The invariants of UI-DROPS-MODEL.")

(defparameter *faults*
  '((:unnamed-passes . rules-need-a-source) (:other-source-passes . source-drags-the-payload)
    (:rules-when-made . locked-stays) (:dropped-on-itself . not-on-itself)
    (:follows-a-remount . source-is-mounted) (:foreign-source . source-was-sent)
    (:outside-target . target-is-shown) (:access-when-made . access-when-it-lands)
    (:old-drop-applied . kept-commits-only))
  "Fault -> the invariant that catches it.")

(defparameter *away*
  '(:rules-when-made :follows-a-remount :outside-target :access-when-made :old-drop-applied
    :queued-applied :source-remounted :source-removed :bin-remounted :bin-out-of-sight
    :access-lost :locked-while-away :too-old)
  "The faults and scenarios that need a drop that waited: they are looked for with AWAY-STEP.")

(defparameter *scenarios*
  '((:queued-applied . "not(sawQueuedApplied)") (:source-remounted . "not(sawSourceRemounted)")
    (:source-removed . "not(sawSourceRemoved)") (:bin-remounted . "not(sawBinRemounted)")
    (:bin-out-of-sight . "not(sawBinOutOfSight)") (:access-lost . "not(sawAccessLost)")
    (:locked-while-away . "not(sawLockedWhileAway)") (:too-old . "not(sawTooOld)")
    (:foreign . "not(sawForeign)") (:without-source . "not(sawWithoutSource)")
    (:other-source . "not(sawOtherSource)") (:unjudged . "not(sawUnjudged)")
    (:switched-off . "not(sawSwitchedOff)") (:itself . "not(sawItself)")
    (:agent-refused . "not(sawAgentRefused)") (:display-refused . "not(sawDisplayRefused)")
    (:from-outside . "not(sawFromOutside)"))
  "Scenario name -> the Quint expression whose violation is a trace that reaches it.")

(defspec ui-drops-model
    (:module "UiDrops"
     :accessor-prefix "ud-"
     :doc "Drops on one ui-protocol run: judged by the node that is dragged, by whom it is sent, and when it lands."
     :instance ("UiDropsTest"
                (views (set 1 2))
                (max-commit 6)
                (max-drops 4)
                (history 2)))

  (const views (set int))
  (const max-commit int)
  (const max-drops int)
  (const history int)

  (type link (or :connected :away))
  (type spot (or :desk :vault))
  (type status (or :queued :applied :ignored :refused-gone :refused-denied :refused-stale
                   :refused-itself :refused-locked :refused-no-source :refused-not-draggable))
  (type fault (or :none :unnamed-passes :other-source-passes :rules-when-made :dropped-on-itself
                  :follows-a-remount :foreign-source :outside-target :access-when-made
                  :old-drop-applied))
  ;; WAS-OFF and WAS-ALLOWED: what the program's rule and the access would have said
  ;; when the drop was made. Nobody may use them: only two faults do.
  (type drop (rec (card int) (from int) (source int) (target int) (made int)
                  (was-off bool) (was-allowed bool)))
  ;; a drop that was judged, what was said of it, and as ghosts the run as it was then
  (type judgement (rec (by int) (drop drop) (queued bool) (said status)
                       (there bool) (given bool) (off bool) (shown bool) (allowed bool) (late bool)))
  (type note (rec (by int) (card int)))

  ;; the program and its tree
  (var ruled bool)
  (var commit int)
  (var births int)
  (var at (map int int) "Node -> the birth that is mounted, 0 for none.")
  (var last-at (map int int) "Node -> its last birth, mounted or not.")
  (var off (set int))
  (var spot spot)
  ;; the views
  (var link (map int link))
  (var view-commit (map int int))
  (var shows (map int (map int int)))
  (var given (map int (set int)) "Ghost: the births a view was ever sent.")
  (var outbox (map int (list drop)))
  (var drops int)
  ;; what the program heard, and what the last action was answered
  (var taken (list note))
  (var last-results (list status))
  (var judged (list judgement))
  (var fault fault)

  (val nodes (to 1 3))

  (def in-part ((who int) (n int) (place spot))
    "The tree WHO is shown has the place of node N: view 2 has the desk alone."
    (:returns bool)
    (or (/= who 2) (= n 2) (and (= n 3) (= place :desk))))

  (def may ((who int) (place spot))
    "Access per view: view 1 may drop on the desk only. The display and agents are no views."
    (:returns bool)
    (or (/= who 1) (= place :desk)))

  (def tree-for ((who int) (now (map int int)) (place spot)) (:returns (map int int))
    (map-of ((n nodes)) (if (in-part who n place) (get now n) 0)))

  (def births-in ((tree (map int int))) (:returns (set int))
    (filter (map nodes (lambda (n) (get tree n))) (lambda (b) (/= b 0))))

  ;; ---- judging a drop ----

  (def there-p ((d drop)) "The source is mounted, or the drop names no node." (:returns bool)
    (or (not (in (field d from) nodes)) (= (get at (field d from)) (field d source))))

  (def source-found ((who int) (d drop))
    "Row 2: a node that is named must be mounted, and in the tree of the view that names it."
    (:returns bool)
    (or (not (in (field d from) nodes))
        (and (or (there-p d)
                 (and (= fault :follows-a-remount) (/= (get at (field d from)) 0)))
             (or (in-part who (field d from) spot) (= fault :foreign-source)))))

  (def source-known ((d drop))
    "Row 3: the source is named and drags the payload, or it is outside."
    (:returns bool)
    (or (= (field d from) 4) (= (field d from) (field d card))
        (and (= fault :unnamed-passes) (= (field d from) 0))
        (and (= fault :other-source-passes) (/= (field d from) 0))))

  (def verdict ((who int) (d drop) (queued bool))
    "A source that is no node first, before any rule. Then the event rules, lowest rank first: 10 :gone (the target), 15 :denied, 20 :stale, 45 :drop (on itself) and the program's :locked, 46 :drop-source."
    (:returns status)
    (if (or (not (source-found who d))
            (/= (get at 3) (field d target))
            (not (or (in-part who 3 spot) (= fault :outside-target))))
        :refused-gone
        (if (not (if (and queued (= fault :access-when-made)) (field d was-allowed) (may who spot)))
            :refused-denied
            (if (and (< (field d made) (- commit history)) (/= fault :old-drop-applied))
                :refused-stale
                (if (and (= (field d from) 3) (/= fault :dropped-on-itself))
                    :refused-itself
                    (if (and ruled (if (and queued (= fault :rules-when-made))
                                       (field d was-off)
                                       (in (field d from) off)))
                        :refused-locked
                        (if (and ruled (not (source-known d)))
                            :refused-no-source
                            :applied)))))))

  (def judge ((acc (list judgement)) (who int) (d drop) (queued bool))
       "One drop. A view that is back has its frame before its drops are judged, so what that frame shows it was sent: a handle it guessed while it was away, of a node that came meanwhile, is not told from one it knows."
       (:returns (list judgement))
       (append acc
               (rec (by who) (drop d) (queued queued) (said (verdict who d queued))
                    (there (there-p d))
                    (given (or (not (in who views)) (not (in (field d from) nodes))
                               (in (field d source)
                                   (union (get given who) (births-in (tree-for who at spot))))))
                    (off (in (field d from) off))
                    (shown (and (= (get at 3) (field d target)) (in-part who 3 spot)))
                    (allowed (may who spot))
                    (late (< (field d made) (- commit history))))))

  (def said-in ((l (list judgement))) (:returns (list status))
    (foldl l (list) (lambda (acc j) (append acc (field j said)))))

  (def heard-in ((l (list judgement))) "The program hears the drops that are applied." (:returns (list note))
    (foldl l taken
           (lambda (acc j) (if (= (field j said) :applied)
                               (append acc (rec (by (field j by)) (card (field (field j drop) card))))
                               acc))))

  (def drop-of ((card int) (from int) (source int) (target int) (made int) (who int)) (:returns drop)
    (rec (card card) (from from) (source source) (target target) (made made)
         (was-off (in from off)) (was-allowed (may who spot))))

  (def handle-for ((n int) (tree (map int int)))
    "The handle a sender with TREE names for node N: the one it shows, else the last one there was."
    (:returns int)
    (if (in n nodes) (if (/= (get tree n) 0) (get tree n) (get last-at n)) 0))

  (action init
    (setf ruled nil commit 1 births 3
          at (map-of ((n (to 1 3))) n) last-at (map-of ((n (to 1 3))) n)
          off (set) spot :desk
          link (map-of ((v views)) :connected)
          view-commit (map-of ((v views)) 1)
          shows (map-of ((v views)) (map-of ((n (to 1 3))) (if (and (= v 2) (= n 1)) 0 n)))
          given (map-of ((v views)) (if (= v 2) (set 2 3) (set 1 2 3)))
          outbox (map-of ((v views)) (list))
          drops 0 taken (list) last-results (list) judged (list)
          fault :none))

  ;; ---- who drops ----

  (action drop-on-bin ((v int) (n int) (m int))
          "A view drops the payload of N on the bin it shows, and names M as the source. Connected: judged at once. Away: it waits (offline rule :queue)."
          (:guard (in v views) (in n nodes) (in m (to 0 3)) (< drops max-drops)
                  (/= (get (get shows v) 3) 0))
          (let ((d (drop-of n m (handle-for m (get shows v)) (get (get shows v) 3)
                            (get view-commit v) v)))
            (if (= (get link v) :away)
                (setf outbox (put outbox v (append (get outbox v) d)) drops (+ drops 1)
                      last-results (list :queued) judged (list))
                (let ((l (judge (list) v d nil)))
                  (setf drops (+ drops 1) judged l last-results (said-in l) taken (heard-in l))))))

  (action agent-drop ((n int))
          "UI-ACT :DROP. The run reads the payload from the source, so the two cannot differ; a source that is not there is :not-draggable."
          (:guard (in n nodes) (< drops max-drops))
          (if (= (get at n) 0)
              (setf drops (+ drops 1) judged (list) last-results (list :refused-not-draggable))
              (let ((l (judge (list) 3 (drop-of n n (get at n) (get at 3) commit 3) nil)))
                (setf drops (+ drops 1) judged l last-results (said-in l) taken (heard-in l)))))

  (def for-display ((s status)) "The display is told no reason." (:returns status)
    (if (= s :applied) :applied :ignored))

  (action display-drop ((n int) (m int))
          "The run's own display, which names its source in *UI-DROP-SOURCE*."
          (:guard (in n nodes) (in m (to 0 3)) (< drops max-drops))
          (let ((l (judge (list) 0 (drop-of n m (handle-for m at) (get at 3) commit 0) nil)))
            (setf drops (+ drops 1) judged l taken (heard-in l)
                  last-results (list (for-display (nth (said-in l) 0))))))

  (action outside-drop ()
    "Something from outside the program, dropped on the bin of the display: a payload of no node, CARD 0."
    (:guard (< drops max-drops))
    (let ((l (judge (list) 0 (drop-of 0 4 0 (get at 3) commit 0) nil)))
      (setf drops (+ drops 1) judged l taken (heard-in l)
            last-results (list (for-display (nth (said-in l) 0))))))

  (action leave ((v int))
    (:guard (in v views) (= (get link v) :connected))
    (setf link (put link v :away) last-results (list) judged (list)))

  (action come-back ((v int))
    "The view is back: its frame first, then the drops that waited, in order."
    (:guard (in v views) (= (get link v) :away))
    (let ((l (foldl (get outbox v) (list) (lambda (acc d) (judge acc v d t))))
          (tree (tree-for v at spot)))
      (setf link (put link v :connected)
            view-commit (put view-commit v commit)
            shows (put shows v tree)
            given (put given v (union (get given v) (births-in tree)))
            outbox (put outbox v (list))
            judged l last-results (said-in l) taken (heard-in l))))

  ;; ---- the program ----

  (def trees-after ((now (map int int)) (place spot)) (:returns (map int (map int int)))
    (map-of ((v views)) (if (= (get link v) :connected) (tree-for v now place) (get shows v))))

  (def given-after ((now (map int int)) (place spot)) (:returns (map int (set int)))
    (map-of ((v views)) (if (= (get link v) :connected)
                            (union (get given v) (births-in (tree-for v now place)))
                            (get given v))))

  (val commits-after (map-of ((v views)) (if (= (get link v) :connected) (+ commit 1) (get view-commit v))))

  (action remount ((n int))
    "Another node takes the place of N, as with a new key."
    (:guard (in n nodes) (< commit max-commit) (/= (get at n) 0))
    (let ((now (put at n (+ births 1))))
      (setf commit (+ commit 1) births (+ births 1)
            at now last-at (put last-at n (+ births 1))
            shows (trees-after now spot) given (given-after now spot) view-commit commits-after
            last-results (list) judged (list))))

  (action toggle-card ((n int))
    "A card goes, or comes back as another node."
    (:guard (in n (to 1 2)) (< commit max-commit))
    (let ((now (put at n (if (= (get at n) 0) (+ births 1) 0))))
      (setf commit (+ commit 1)
            births (if (= (get at n) 0) (+ births 1) births)
            at now last-at (if (= (get at n) 0) (put last-at n (+ births 1)) last-at)
            shows (trees-after now spot) given (given-after now spot) view-commit commits-after
            last-results (list) judged (list))))

  (action switch-card ((n int))
    "A card is switched off, or on again; it stays the node it is."
    (:guard (in n (to 1 2)) (< commit max-commit) (/= (get at n) 0))
    (setf commit (+ commit 1)
          off (if (in n off) (exclude off (set n)) (union off (set n)))
          view-commit commits-after last-results (list) judged (list)))

  (action move-bin ()
    "The bin moves between the desk and the vault, and keeps its handle."
    (:guard (< commit max-commit))
    (let ((place (if (= spot :desk) :vault :desk)))
      (setf commit (+ commit 1) spot place
            shows (trees-after at place) given (given-after at place) view-commit commits-after
            last-results (list) judged (list))))

  ;; ---- invariants ----

  (def none-applied ((bad (set int)))
    "BAD: the places in JUDGED of what must not be; none of them was applied."
    (:returns bool)
    (forall bad (lambda (i) (/= (field (nth judged i) said) :applied))))

  (val places (filter (to 0 (- max-drops 1)) (lambda (i) (< i (length judged)))))

  (invariant rules-need-a-source
             "Row 3: where the program has a rule about drops, one that names no source is not applied."
             (none-applied (filter places
                                   (lambda (i) (and ruled (= (field (field (nth judged i) drop) from) 0))))))
  (invariant source-drags-the-payload
             "Row 3: where the program has a rule about drops, a node that is named drags what is dropped."
             (none-applied (filter places
                                   (lambda (i) (let ((d (field (nth judged i) drop)))
                                                 (and ruled (in (field d from) nodes)
                                                      (/= (field d from) (field d card))))))))

  (invariant locked-stays
    "Row 1: no drop is applied that the program's rule refuses for its source, as the source is when the drop is judged."
    (none-applied (filter places (lambda (i) (and ruled (field (nth judged i) off))))))

  (invariant not-on-itself
    "Row 1, the default rule: a node is not dropped on itself, in any program."
    (none-applied (filter places (lambda (i) (= (field (field (nth judged i) drop) from) 3)))))

  (invariant source-is-mounted
    "Row 2: a drop does not come from a node that is gone, also not from the one in its place."
    (none-applied (filter places (lambda (i) (not (field (nth judged i) there))))))

  (invariant source-was-sent
    "Row 2: no view drops a node it was never sent."
    (none-applied (filter places (lambda (i) (not (field (nth judged i) given))))))

  (invariant target-is-shown
    "V9: a view drops on a node of its own tree."
    (none-applied (filter places (lambda (i) (not (field (nth judged i) shown))))))

  (invariant access-when-it-lands
    "V26: access is asked when the drop is judged, wherever the bin was when it was made."
    (none-applied (filter places (lambda (i) (not (field (nth judged i) allowed))))))

  (invariant kept-commits-only
    "UD :stale: a drop older than the commits the run keeps is not applied."
    (none-applied (filter places (lambda (i) (field (nth judged i) late)))))

  ;; ---- scenarios (reached by simulating against their negation) ----

  (def said-of ((s status) (queued bool)) (:returns (set int))
    (filter places (lambda (i) (and (= (field (nth judged i) said) s)
                                    (= (field (nth judged i) queued) queued)))))

  (def from-of ((i int)) (:returns int) (field (field (nth judged i) drop) from))
  (def named-well ((i int)) (:returns bool)
    (and (/= (from-of i) 0) (= (from-of i) (field (field (nth judged i) drop) card))))

  (val saw-queued-applied
    (exists (said-of :applied t) (lambda (i) (and ruled (named-well i)))))
  (val saw-source-remounted
    (exists (said-of :refused-gone t)
            (lambda (i) (and (named-well i) (not (field (nth judged i) there)) (field (nth judged i) shown)
                             (/= (get at (from-of i)) 0)))))
  (val saw-source-removed
    (exists (said-of :refused-gone t)
            (lambda (i) (and (named-well i) (not (field (nth judged i) there)) (field (nth judged i) shown)
                             (= (get at (from-of i)) 0)))))
  (val saw-bin-remounted
    (exists (said-of :refused-gone t)
            (lambda (i) (and (named-well i) (field (nth judged i) there)
                             (/= (field (field (nth judged i) drop) target) (get at 3))))))
  (val saw-bin-out-of-sight
    (exists (said-of :refused-gone t)
            (lambda (i) (and (named-well i) (/= (from-of i) 3) (field (nth judged i) there)
                             (= (field (field (nth judged i) drop) target) (get at 3))))))
  (val saw-access-lost
    (exists (said-of :refused-denied t)
            (lambda (i) (and (named-well i) (field (field (nth judged i) drop) was-allowed)))))
  (val saw-locked-while-away
    (exists (said-of :refused-locked t)
            (lambda (i) (and (named-well i) (not (field (field (nth judged i) drop) was-off))))))
  (val saw-too-old (exists (said-of :refused-stale t) (lambda (i) (named-well i))))
  (val saw-foreign "A connected view names a node that is mounted and that it was never sent."
    (exists (said-of :refused-gone nil)
            (lambda (i) (and (field (nth judged i) there) (not (field (nth judged i) given))))))
  (val saw-without-source
    (exists (said-of :refused-no-source nil) (lambda (i) (= (from-of i) 0))))
  (val saw-other-source
    (exists (said-of :refused-no-source nil) (lambda (i) (in (from-of i) (to 1 2)))))
  (val saw-unjudged "No rule about drops: a view's drop without a source is applied (ui-protocol#112)."
    (exists (said-of :applied nil)
            (lambda (i) (and (= (from-of i) 0) (in (field (nth judged i) by) views)))))
  (val saw-switched-off "No rule about drops: a card that is switched off can be dropped."
    (exists (said-of :applied nil) (lambda (i) (and (not ruled) (named-well i) (field (nth judged i) off)))))
  (val saw-itself
    (exists (said-of :refused-itself nil) (lambda (i) (and (not ruled) (in (field (nth judged i) by) views)))))
  (val saw-agent-refused (= last-results (list :refused-not-draggable)))
  (val saw-display-refused
    (exists (said-of :refused-locked nil) (lambda (i) (= (field (nth judged i) by) 0))))
  (val saw-from-outside
    (exists (said-of :applied nil) (lambda (i) (and ruled (= (from-of i) 4)))))

  (:spec-only
   (action start-with ((f fault) (r bool))
     (setf ruled r commit 1 births 3
           at (map-of ((n (to 1 3))) n) last-at (map-of ((n (to 1 3))) n)
           off (set) spot :desk
           link (map-of ((v views)) :connected)
           view-commit (map-of ((v views)) 1)
           shows (map-of ((v views)) (map-of ((n (to 1 3))) (if (and (= v 2) (= n 1)) 0 n)))
           given (map-of ((v views)) (if (= v 2) (set 2 3) (set 1 2 3)))
           outbox (map-of ((v views)) (list))
           drops 0 taken (list) last-results (list) judged (list)
           fault f))
   (action any-init
     "A program with a rule about drops, or one without."
     (nondet (r (one-of (set t nil))) (start-with :none r)))
   (action faulty-init
     (nondet (f (one-of (set :unnamed-passes :other-source-passes :rules-when-made :dropped-on-itself
                             :follows-a-remount :foreign-source :outside-target :access-when-made
                             :old-drop-applied)))
       (nondet (r (one-of (set t nil))) (start-with f r))))

   (action step
           (nondet (v (one-of views))
                   (nondet (n (one-of (to 1 3)))
                           (any (nondet (m (one-of (set n))) (any (drop-on-bin v n m) (display-drop n m)))
                                (nondet (m (one-of (to 0 3))) (any (drop-on-bin v n m) (display-drop n m)))
                                (leave v) (come-back v) (agent-drop n) outside-drop
                                (remount n) (toggle-card n) (switch-card n) move-bin))))
   (action away-step
           "The same model with views alone, that drag what they show and name it: a random run has more drops that wait, and a wire can say them all."
           (nondet (v (one-of views))
                   (nondet (n (one-of (to 1 3)))
                           (any (nondet (m (one-of (filter (set n) (lambda (x) (/= (get (get shows v) x) 0)))))
                                        (drop-on-bin v n m))
                                (leave v) (come-back v)
                                (remount n) (toggle-card n) (switch-card n) move-bin))))

   (run a-queued-drop-is-applied-test
     (expect (then (then (then init (leave 1)) (drop-on-bin 1 1 1)) (come-back 1))
             (and (= last-results (list :applied)) (= taken (list (rec (by 1) (card 1)))))))
   (run a-drop-does-not-follow-a-remount-test
     (expect (then (then (then (then init (leave 1)) (drop-on-bin 1 1 1)) (remount 1)) (come-back 1))
             (and (= last-results (list :refused-gone)) (= taken (list)))))
   (run access-is-asked-when-it-lands-test
     (expect (then (then (then (then init (leave 1)) (drop-on-bin 1 1 1)) move-bin) (come-back 1))
             (= last-results (list :refused-denied))))
   (run a-view-names-no-node-of-another-test
     (expect (then init (drop-on-bin 2 1 1)) (= last-results (list :refused-gone))))
   (run without-a-rule-no-source-is-needed-test
     (expect (then init (drop-on-bin 1 1 0)) (= last-results (list :applied))))
   (run a-rule-needs-the-source-test
     (expect (then (then (then (start-with :none t) (drop-on-bin 1 1 0)) (switch-card 1)) (drop-on-bin 1 1 1))
             (and (= last-results (list :refused-locked)) (= taken (list)))))))
