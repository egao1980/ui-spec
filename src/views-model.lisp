(in-package #:ui-spec.views)

;;; Several views on one ui-protocol run, as one DEFSPEC. Source of truth:
;;; cl-stack docs/capabilities/ui.md, "UV contract", "UV contract decisions"
;;; (cited as V<n>) and "UV as built"; for the value rules "UR contract" and its
;;; decisions (R<n>). UI-SPEC:UI-RUN-MODEL is the model of one view's link,
;;; outbox and resends; what it covers is left out here: event ids, resends, the
;;; away timeout, requests, and an away view that sends.
;;;
;;; The run's own mirror is a window with a title, a panel, and one field with a
;;; run key, which stands in the panel or in the window. The mirror of the class
;;; :COMPACT is a window with a label and a field of its own. Both fields show
;;; the program's one value and report into it. A view attaches in one of three
;;; shapes: the whole of the run's mirror, the panel of it (a subtree view), or
;;; the :COMPACT mirror. The audience rules are (UI-AUDIENCE-RULES :ECHO :PER-VIEW).
;;;
;;; Every action is atomic and ends with the batch it causes. FRAMES is what each
;;; view was sent in the action, SHOWN what the field of the view's own tree says.
;;; A frame is told by its kind, its commit, whether it has an op at all, and the
;;; values of its (:SET FIELD :VALUE X) ops in order.
;;;
;;; FAULT is :NONE in every state that INIT leads to. FAULTY-INIT takes one of
;;; *FAULTS* instead: the same model with one rule of the contract broken, which
;;; shows that the invariant of that rule can fail.

(defparameter *invariants*
  '(connected-is-current a-frame-per-commit views-agree no-echo-to-reporter end-detaches-all
    only-own-nodes readers-change-nothing mirror-per-class-in-use)
  "The invariants of UI-VIEWS-MODEL.")

(defparameter *faults*
  '((:frame-skipped . connected-is-current) (:idle-frame . a-frame-per-commit)
    (:echo-lost . views-agree) (:echo-to-reporter . no-echo-to-reporter)
    (:end-keeps-away . end-detaches-all) (:outside-applied . only-own-nodes)
    (:denied-applied . readers-change-nothing) (:mirror-kept . mirror-per-class-in-use))
  "Fault -> the invariant that catches it.")

(defparameter *away*
  '(:outside-applied :outside :stale-value :tree-frame :owed-while-away :fresh-field)
  "The faults and scenarios that need a trip away: they are looked for with the step AWAY-STEP.")

(defparameter *scenarios*
  '((:outside . "not(sawOutside)") (:denied . "not(sawDenied)") (:stale-value . "not(sawStaleValue)")
    (:two-values . "not(sawTwoValues)") (:fresh-field . "not(sawFreshField)")
    (:owed-while-away . "not(sawOwedWhileAway)") (:tree-frame . "not(sawTreeFrame)")
    (:end-with-away . "not(sawEndWithAway)") (:mirror-dropped . "not(sawMirrorDropped)")
    (:silent-report . "not(sawSilentReport)") (:mirror-echo . "not(sawMirrorEcho)"))
  "Scenario name -> the Quint expression whose violation is a trace that reaches it.")

(defspec ui-views-model
    (:module "UiViews"
     :accessor-prefix "uv-"
     :doc "Several views on one ui-protocol run (UV contract): mirrors per class, frames, subtree views, reported values, access, the end."
     :instance ("UiViewsTest"
                (views (set 1 2 3))
                (readers (set 3))
                (max-commit 6)
                (max-reports 2)
                (history 2)))

  (const views (set int))
  (const readers (set int))
  (const max-commit int)
  (const max-reports int)
  (const history int)

  (type link (or :connected :away :detached))
  (type shape (or :whole :panel :compact))
  (type place (or :in-panel :in-window))
  (type kind (or :tree :ops :end))
  (type status (or :queued :applied :refused-gone :refused-denied :refused-stale :refused-detached))
  (type fault (or :none :frame-skipped :idle-frame :echo-lost :echo-to-reporter :end-keeps-away
                  :outside-applied :denied-applied :mirror-kept))
  (type frame (rec (kind kind) (at-commit int) (touched bool) (told (list int))))
  ;; what a commit has for a view, and what an away view is owed; FRESH: the
  ;; field was created for it
  (type share (rec (touched bool) (told (list int)) (fresh bool)))
  ;; (:changed H :value N AUTHOR): the last change of a field's value; author 0
  ;; is the program
  (type change (rec (at-commit int) (authors (set int))))
  (type entry (rec (made int) (text int)))
  ;; the views' side of the state
  (type world (rec (vcommit (map int int)) (sees (map int bool)) (shown (map int int))
                   (conflict (set int)) (owed (map int share)) (frames (map int (list frame)))))
  ;; the reports of one batch, folded: FULL- for the run's mirror, MINI- for
  ;; :COMPACT; BY is the last reporter there, 0 for none
  (type batch (rec (out (list status)) (text int) (authors (set int))
                   (full-by int) (full-text int) (full-change change)
                   (mini-by int) (mini-text int) (mini-change change)
                   (strays int)))

  ;; the run
  (var commit int)
  (var ended bool)
  (var value int)
  (var panel-on bool)
  (var place place)
  (var field-at int)
  (var full-change change)
  (var mini-change change)
  (var mirrors (set shape))
  ;; the views
  (var used (set int))
  (var link (map int link))
  (var shape (map int shape))
  (var view-commit (map int int))
  (var sees (map int bool))
  (var shown (map int int))
  (var conflict (set int))
  (var owed (map int share))
  (var outbox (map int (list entry)))
  (var reports (map int int))
  ;; what the last action did: the frames, the results, and as ghosts the view
  ;; that attached or came back (0: none), the value of the last report into its
  ;; mirror per view (0: none), a commit or not
  (var frames (map int (list frame)))
  (var last-results (list status))
  (var asked int)
  (var reported (map int int))
  (var made-commit bool)
  ;; ghosts: who ever changed the value, and events applied to a node the sender
  ;; does not show
  (var writers (set int))
  (var strays int)
  (var fault fault)

  (val nothing (rec (touched nil) (told (list)) (fresh nil)))
  (val unchanged (rec (at-commit 0) (authors (set))))
  (val no-frames (map-of ((k views)) (list)))
  (val none-reported (map-of ((k views)) 0))

  (def live ((k int)) "The run has not given the view up." (:returns bool)
    (/= (get link k) :detached))

  (def compact-p ((k int)) (:returns bool) (= (get shape k) :compact))

  (def holds ((s shape) (on bool) (spot place))
    "A view of shape S has a field in its tree when the panel is ON and the field of the run's mirror at SPOT."
    (:returns bool)
    (if (= s :compact) t
        (if (= s :panel)
            (and on (= spot :in-panel))
            (or on (= spot :in-window)))))

  (def in-tree ((k int)) (:returns bool)
    (holds (get shape k) panel-on place))

  (val mounted "The field of the run's mirror is mounted."
    (or panel-on (= place :in-window)))

  (def last-of ((l (list int)) (other int)) (:returns int)
    (if (= (length l) 0) other (nth l (- (length l) 1))))

  (val here
    "The views as they are, with no frame yet in this action."
    (rec (vcommit view-commit) (sees sees) (shown shown) (conflict conflict) (owed owed)
         (frames no-frames)))

  ;; ---- frames ----

  (def field-after ((s share) (shows bool) (text int) (old int))
    "What the field of a view says after a frame with S; TEXT is the run's value then."
    (:returns int)
    (if (not shows) 0 (if (field s fresh) text (last-of (field s told) old))))

  (def settled ((s share) (shows bool))
    "The frame gave the view the run's value, or the view has no field left."
    (:returns bool)
    (or (not shows) (field s fresh) (> (length (field s told)) 0)))

  (def both-shares ((a share) (b share)) (:returns share)
    (rec (touched (or (field a touched) (field b touched)))
         (told (foldl (field b told) (field a told) (lambda (l x) (append l x))))
         (fresh (or (field a fresh) (field b fresh)))))

  (def commit-to ((w world) (links (map int link)) (shares (map int share)) (now (map int bool)) (text int))
    "UV frames, V6: one commit. Every connected view is sent its share as a frame, also with no op; an away view is owed it. NOW: whose tree has the field after it."
    (:returns world)
    (let ((n (+ commit 1))
          (got (filter views (lambda (k)
                               (and (= (get links k) :connected)
                                    (or (/= fault :frame-skipped)
                                        (field (get shares k) touched)))))))
      (rec (vcommit (map-of ((k views)) (if (in k got) n (get (field w vcommit) k))))
           (sees (map-of ((k views)) (if (in k got) (get now k) (get (field w sees) k))))
           (shown (map-of ((k views))
                    (if (in k got)
                        (field-after (get shares k) (get now k) text (get (field w shown) k))
                        (get (field w shown) k))))
           (conflict (filter (field w conflict)
                             (lambda (k) (not (and (in k got) (settled (get shares k) (get now k)))))))
           (owed (map-of ((k views))
                   (if (= (get links k) :away)
                       (both-shares (get (field w owed) k) (get shares k))
                       (get (field w owed) k))))
           (frames (map-of ((k views))
                     (if (in k got)
                         (append (get (field w frames) k)
                                 (rec (kind :ops) (at-commit n) (touched (field (get shares k) touched))
                                      (told (field (get shares k) told))))
                         (get (field w frames) k)))))))

  (def resync-one ((w world) (v int))
    "UI-RESYNC :VIEW for a view that comes back with the commit it has: the ops it is owed while the run keeps every commit after it, else the whole of what it shows."
    (:returns world)
    (let ((s (get (field w owed) v))
          (kept (>= (get (field w vcommit) v) (- commit history))))
      (rec (vcommit (put (field w vcommit) v commit))
           (sees (put (field w sees) v (in-tree v)))
           (shown (put (field w shown) v
                       (if kept
                           (field-after s (in-tree v) value (get (field w shown) v))
                           (if (in-tree v) value 0))))
           (conflict (if (and kept (not (settled s (in-tree v))))
                         (field w conflict)
                         (exclude (field w conflict) (set v))))
           (owed (put (field w owed) v nothing))
           (frames (put (field w frames) v
                        (list (if kept
                                  (rec (kind :ops) (at-commit commit) (touched (field s touched))
                                       (told (field s told)))
                                  (rec (kind :tree) (at-commit commit)
                                       (touched (or (/= (get shape v) :panel) panel-on))
                                       (told (list))))))))))

  ;; ---- reports ----

  (val no-reports
    (rec (out (list)) (text value) (authors (set))
         (full-by 0) (full-text value) (full-change full-change)
         (mini-by 0) (mini-text value) (mini-change mini-change)
         (strays strays)))

  (def judge ((acc batch) (v int) (r entry) (queued bool))
    "The event rules, lowest rank first: 10 :gone (the handle is not mounted, or is not in the sender's tree, V9), 15 :denied (V26), 20 :stale (older than the kept commits), 25 :stale (a queued value, and someone else changed it since: R3, R5, R9)."
    (:returns status)
    (let ((c (if (compact-p v) (field acc mini-change) (field acc full-change))))
      (if (or (and (not (compact-p v)) (or (not mounted) (< (field r made) field-at)))
              (and (not (in-tree v)) (/= fault :outside-applied)))
          :refused-gone
          (if (and (in v readers) (/= fault :denied-applied))
              :refused-denied
              (if (or (< (field r made) (- commit history))
                      (and queued (> (field c at-commit) (field r made))
                           (exists (field c authors) (lambda (a) (/= a v)))))
                  :refused-stale
                  :applied)))))

  (def deliver-one ((acc batch) (v int) (r entry) (queued bool))
    "UI-DELIVER: a reported value is recorded in the reporter's mirror, as a change numbered as the commit being made (R3)."
    (:returns batch)
    (let ((s (judge acc v r queued))
          (c (rec (at-commit (+ commit 1)) (authors (set v)))))
      (if (/= s :applied)
          (with acc out (append (field acc out) s))
          (rec (out (append (field acc out) s))
               (text (field r text))
               (authors (union (field acc authors) (set v)))
               (full-by (if (compact-p v) (field acc full-by) v))
               (full-text (if (compact-p v) (field acc full-text) (field r text)))
               (full-change (if (compact-p v) (field acc full-change) c))
               (mini-by (if (compact-p v) v (field acc mini-by)))
               (mini-text (if (compact-p v) (field r text) (field acc mini-text)))
               (mini-change (if (compact-p v) c (field acc mini-change)))
               (strays (+ (field acc strays) (if (in-tree v) 0 1)))))))

  (def full-differs ((b batch)) "The reconcile sets the value in the run's mirror." (:returns bool)
    (and mounted (/= (field b full-text) (field b text))))

  (def mini-differs ((b batch)) (:returns bool)
    (and (in :compact mirrors) (/= (field b mini-text) (field b text))))

  (def commits-p ((b batch))
    "V12, V13: a batch is a commit when a mirror has ops or a reported value is owed to someone. The display shows the run's mirror, so it is owed every value that a view reports there."
    (:returns bool)
    (or (/= (field b full-by) 0) (full-differs b) (mini-differs b)
        (and (/= (field b mini-by) 0)
             (exists views (lambda (k) (and (live k) (compact-p k) (/= k (field b mini-by))))))))

  (def told-to ((b batch) (k int))
    "The reported value for a view in its audience (it shows the node and did not report it last, V14), then the :set of the reconcile."
    (:returns (list int))
    (let ((by (if (compact-p k) (field b mini-by) (field b full-by)))
          (echo (if (compact-p k) (field b mini-text) (field b full-text)))
          (differs (if (compact-p k) (mini-differs b) (full-differs b)))
          (shows (and (live k) (in-tree k))))
      (let ((echoes (if (and shows (/= by 0) (/= fault :echo-lost)
                             (or (/= by k) (= fault :echo-to-reporter)))
                        (list echo)
                        (list))))
        (if (and shows differs) (append echoes (field b text)) echoes))))

  (def after-batch ((w world) (links (map int link)) (b batch)) (:returns world)
    (if (commits-p b)
        (commit-to w links
                   (map-of ((k views))
                     (rec (touched (> (length (told-to b k)) 0)) (told (told-to b k)) (fresh nil)))
                   (map-of ((k views)) (in-tree k))
                   (field b text))
        w))

  (def full-change-after ((b batch)) (:returns change)
    (if (full-differs b)
        (rec (at-commit (+ commit 1)) (authors (field b authors)))
        (field b full-change)))

  (def mini-change-after ((b batch)) (:returns change)
    (if (mini-differs b)
        (rec (at-commit (+ commit 1)) (authors (field b authors)))
        (field b mini-change)))

  (def reported-in ((b batch)) (:returns (map int int))
    (map-of ((k views))
      (if (= k (field b full-by)) (field b full-text)
          (if (= k (field b mini-by)) (field b mini-text) 0))))

  (def typed ((w world) (v int) (text int))
    "The view's own field takes what the person typed."
    (:returns world)
    (with w shown (put (field w shown) v text)))

  (def answered ((w world) (v int) (s status))
    "A refused report leaves the typed value in the view's own tree (R19): the view differs from the run until a frame gives it the value again."
    (:returns world)
    (with w conflict
      (if (and (/= s :applied) (get (field w sees) v) (/= (get (field w shown) v) value))
          (union (field w conflict) (set v))
          (exclude (field w conflict) (set v)))))

  ;; ---- the program's commits ----

  (def program-commit ((shares (map int share)) (on bool) (spot place) (text int)) (:returns world)
    (commit-to here link shares (map-of ((k views)) (holds (get shape k) on spot)) text))

  (def touch ((op-whole bool) (op-panel bool) (new-whole bool) (new-panel bool))
       "The shares of a commit in the run's mirror that sets no value."
       (:returns (map int share))
       (map-of ((k views))
               (if (= (get shape k) :whole)
                   (rec (touched op-whole) (told (list)) (fresh new-whole))
                   (if (= (get shape k) :panel)
                       (rec (touched op-panel) (told (list)) (fresh new-panel))
                       nothing))))

  (val quiet-frames
    "No commit, no frame (V6)."
    (map-of ((k views))
      (if (and (= fault :idle-frame) (= (get link k) :connected))
          (list (rec (kind :ops) (at-commit commit) (touched nil) (told (list))))
          (list))))

  (action init
    (setf commit 1 ended nil value 0 panel-on t place :in-panel field-at 1
          full-change (rec (at-commit 0) (authors (set)))
          mini-change (rec (at-commit 0) (authors (set)))
          mirrors (set :whole)
          used (set)
          link (map-of ((k views)) :detached)
          shape (map-of ((k views)) :whole)
          view-commit (map-of ((k views)) 0)
          sees (map-of ((k views)) nil)
          shown (map-of ((k views)) 0)
          conflict (set)
          owed (map-of ((k views)) (rec (touched nil) (told (list)) (fresh nil)))
          outbox (map-of ((k views)) (list))
          reports (map-of ((k views)) 0)
          frames (map-of ((k views)) (list))
          last-results (list)
          asked 0
          reported (map-of ((k views)) 0)
          made-commit nil writers (set) strays 0
          fault :none))

  ;; ---- the views ----

  (action attach-view ((v int) (how shape))
    "UV mirrors, V2, V7, V8: a new view takes the whole of what it shows. The first :COMPACT view makes that mirror, which is no commit."
    (:guard (in v views) (not ended) (not (in v used)))
    (setf used (union used (set v))
          link (put link v :connected)
          shape (put shape v how)
          mirrors (if (= how :compact) (union mirrors (set :compact)) mirrors)
          mini-change (if (and (= how :compact) (not (in :compact mirrors))) unchanged mini-change)
          view-commit (put view-commit v commit)
          sees (put sees v (holds how panel-on place))
          shown (put shown v (if (holds how panel-on place) value 0))
          frames (put no-frames v
                      (list (rec (kind :tree) (at-commit commit) (touched (or (/= how :panel) panel-on))
                                 (told (list)))))
          last-results (list) asked v reported none-reported made-commit nil))

  (action drop-view ((v int))
    "The link drops; from here on the view is owed what it is not sent."
    (:guard (in v views) (= (get link v) :connected))
    (setf link (put link v :away)
          owed (put owed v nothing)
          frames quiet-frames last-results (list) asked 0 reported none-reported made-commit nil))

  (action close-view ((v int))
    "The view is given up. The mirror of a class goes with the last view of it; that is no commit."
    (:guard (in v views) (live v))
    (setf link (put link v :detached)
          mirrors (if (or (= fault :mirror-kept)
                          (exists views (lambda (k) (and (/= k v) (live k) (compact-p k)))))
                      mirrors
                      (exclude mirrors (set :compact)))
          frames quiet-frames last-results (list) asked 0 reported none-reported made-commit nil))

  (action report ((v int) (x int))
    "A person types X into the field of a view. Connected: the run judges it at once and the batch follows. Away: it waits (offline rule :queue)."
    (:guard (in v views) (live v) (get sees v) (< (get reports v) max-reports)
            (or (= (get link v) :away) (< commit max-commit)))
    (all
     (setf reports (put reports v (+ (get reports v) 1)) asked 0)
     (if (= (get link v) :away)
         (setf shown (put shown v x)
               outbox (put outbox v (append (get outbox v) (rec (made (get view-commit v)) (text x))))
               frames quiet-frames last-results (list :queued) reported none-reported made-commit nil)
         (let ((b (deliver-one no-reports v (rec (made (get view-commit v)) (text x)) nil)))
           (let ((w (after-batch (answered (typed here v x) v (nth (field b out) 0)) link b)))
             (setf commit (if (commits-p b) (+ commit 1) commit)
                   made-commit (commits-p b)
                   value (field b text)
                   full-change (full-change-after b) mini-change (mini-change-after b)
                   last-results (field b out)
                   reported (reported-in b)
                   writers (union writers (field b authors)) strays (field b strays)
                   view-commit (field w vcommit) sees (field w sees) shown (field w shown)
                   conflict (field w conflict) owed (field w owed) frames (field w frames)))))))

  (action race ((v int) (u int) (x int) (y int))
    "Two connected views report in one batch, V first (V14)."
    (:guard (in v views) (in u views) (/= v u) (< commit max-commit)
            (= (get link v) :connected) (= (get link u) :connected) (get sees v) (get sees u)
            (< (get reports v) max-reports) (< (get reports u) max-reports))
    (let ((b (deliver-one (deliver-one no-reports v (rec (made (get view-commit v)) (text x)) nil)
                          u (rec (made (get view-commit u)) (text y)) nil)))
      (let ((w (after-batch (answered (answered (typed (typed here v x) u y) v (nth (field b out) 0))
                                      u (nth (field b out) 1))
                            link b)))
        (setf reports (put (put reports v (+ (get reports v) 1)) u (+ (get reports u) 1))
              asked 0
              commit (if (commits-p b) (+ commit 1) commit)
              made-commit (commits-p b)
              value (field b text)
              full-change (full-change-after b) mini-change (mini-change-after b)
              last-results (field b out)
              reported (reported-in b)
              writers (union writers (field b authors)) strays (field b strays)
              view-commit (field w vcommit) sees (field w sees) shown (field w shown)
              conflict (field w conflict) owed (field w owed) frames (field w frames)))))

  (action return-view ((v int))
    "The view is back: it takes what it is owed, then sends its outbox in order, marked as queued; the batch follows. The outbox of a view that was given up comes back refused."
    (:guard (in v views)
            (or (and (= (get link v) :away) (or (< commit max-commit) (= (length (get outbox v)) 0)))
                (and (in v used) (= (get link v) :detached) (> (length (get outbox v)) 0))))
    (if (= (get link v) :detached)
        (setf last-results (foldl (get outbox v) (list) (lambda (l r) (append l :refused-detached)))
              outbox (put outbox v (list))
              frames quiet-frames asked 0 reported none-reported made-commit nil)
        (let ((b (foldl (get outbox v) no-reports (lambda (acc r) (deliver-one acc v r t))))
              (links (put link v :connected)))
          (let ((r (resync-one here v))
                (n (length (get outbox v))))
            (let ((w (after-batch (if (= n 0) r (answered r v (nth (field b out) (- n 1)))) links b)))
              (setf link links
                    outbox (put outbox v (list))
                    asked v
                    commit (if (commits-p b) (+ commit 1) commit)
                    made-commit (commits-p b)
                    value (field b text)
                    full-change (full-change-after b) mini-change (mini-change-after b)
                    last-results (field b out)
                    reported (reported-in b)
                    writers (union writers (field b authors)) strays (field b strays)
                    view-commit (field w vcommit) sees (field w sees) shown (field w shown)
                    conflict (field w conflict) owed (field w owed) frames (field w frames)))))))

  ;; ---- the program ----

  (action commit-title ()
    "The window's title: an op for whole views, an empty frame for the others."
    (:guard (not ended) (< commit max-commit))
    (let ((w (program-commit (touch t nil nil nil) panel-on place value)))
      (setf commit (+ commit 1) made-commit t last-results (list) asked 0 reported none-reported
            view-commit (field w vcommit) sees (field w sees) shown (field w shown)
            conflict (field w conflict) owed (field w owed) frames (field w frames))))

  (action commit-mini ()
    "The label of the :COMPACT tree: a commit only while that mirror is there (V5)."
    (:guard (not ended) (< commit max-commit))
    (if (in :compact mirrors)
        (let ((w (program-commit (map-of ((k views))
                                   (if (compact-p k) (rec (touched t) (told (list)) (fresh nil)) nothing))
                                 panel-on place value)))
          (setf commit (+ commit 1) made-commit t last-results (list) asked 0 reported none-reported
                view-commit (field w vcommit) sees (field w sees) shown (field w shown)
                conflict (field w conflict) owed (field w owed) frames (field w frames)))
        (setf frames quiet-frames last-results (list) asked 0 reported none-reported made-commit nil)))

  (action toggle-panel ()
    "The panel goes, or comes back as a new node, with the field when it stands there."
    (:guard (not ended) (< commit max-commit))
    (let ((born (and (not panel-on) (= place :in-panel))))
      (let ((w (program-commit (touch t t born born) (not panel-on) place value)))
        (setf panel-on (not panel-on)
              field-at (if born (+ commit 1) field-at)
              full-change (if born unchanged full-change)
              commit (+ commit 1) made-commit t last-results (list) asked 0 reported none-reported
              view-commit (field w vcommit) sees (field w sees) shown (field w shown)
              conflict (field w conflict) owed (field w owed) frames (field w frames)))))

  (action move-field ()
    "The field moves between the panel and the window. It has a run key, so it keeps its handle; for a panel view it is removed, or created."
    (:guard (not ended) (< commit max-commit) panel-on)
    (let ((spot (if (= place :in-panel) :in-window :in-panel)))
      (let ((w (program-commit (touch t t nil (= spot :in-panel)) panel-on spot value)))
        (setf place spot
              commit (+ commit 1) made-commit t last-results (list) asked 0 reported none-reported
              view-commit (field w vcommit) sees (field w sees) shown (field w shown)
              conflict (field w conflict) owed (field w owed) frames (field w frames)))))

  (action commit-value ((x int))
    "The program changes the value itself: every mirror with a field has the op."
    (:guard (not ended) (< commit max-commit) (/= x value))
    (if (or mounted (in :compact mirrors))
        (let ((w (program-commit (map-of ((k views))
                                   (if (in-tree k) (rec (touched t) (told (list x)) (fresh nil)) nothing))
                                 panel-on place x))
              (c (rec (at-commit (+ commit 1)) (authors (set 0)))))
          (setf value x
                full-change (if mounted c full-change)
                mini-change (if (in :compact mirrors) c mini-change)
                commit (+ commit 1) made-commit t last-results (list) asked 0 reported none-reported
                view-commit (field w vcommit) sees (field w sees) shown (field w shown)
                conflict (field w conflict) owed (field w owed) frames (field w frames)))
        (setf value x
              frames quiet-frames last-results (list) asked 0 reported none-reported made-commit nil)))

  (action quit ()
    "UV the end of a run, V16, V17: one last frame that empties the tree of each connected view, with no commit of its own; then every view is given up, the away ones too."
    (:guard (not ended) (exists views (lambda (k) (live k))))
    (setf ended t
          link (map-of ((k views))
                       (if (and (= fault :end-keeps-away) (= (get link k) :away)) :away :detached))
          mirrors (if (= fault :mirror-kept) mirrors (exclude mirrors (set :compact)))
          sees (map-of ((k views)) (and (get sees k) (/= (get link k) :connected)))
          shown (map-of ((k views)) (if (= (get link k) :connected) 0 (get shown k)))
          conflict (filter conflict (lambda (k) (/= (get link k) :connected)))
          frames (map-of ((k views))
                         (if (= (get link k) :connected)
                             (list (rec (kind :end) (at-commit commit)
                                        (touched (or (/= (get shape k) :panel) panel-on))
                                        (told (list))))
                             (list)))
          last-results (list) asked 0 reported none-reported made-commit nil))

  ;; ---- invariants ----

  (invariant connected-is-current
    "UV frames: a connected view is on the run's commit after every commit."
    (forall views (lambda (k) (implies (= (get link k) :connected) (= (get view-commit k) commit)))))

  (invariant a-frame-per-commit
    "V6: one frame for an attach or a return, one for a commit, and no other."
    (or ended
        (forall views (lambda (k)
                        (= (length (get frames k))
                           (+ (if (= k asked) 1 0)
                              (if (and made-commit (= (get link k) :connected)) 1 0)))))))

  (invariant views-agree
    "The tree of a connected view is the run's: the field is there when its mirror has it in what the view shows, with the program's value, unless a refused report left another one."
    (forall views (lambda (k)
                    (or (/= (get link k) :connected)
                        (and (iff (get sees k) (in-tree k))
                             (or (not (get sees k)) (in k conflict) (= (get shown k) value)))))))

  (invariant no-echo-to-reporter
    "UV reported values: no view is sent an op for a value it reported."
    (forall views (lambda (k)
                    (or (= (get reported k) 0) (not made-commit) (/= (get link k) :connected)
                        (= (length (get frames k)) 0)
                        (= (length (select (field (nth (get frames k) (- (length (get frames k)) 1)) told)
                                           (lambda (x) (= x (get reported k)))))
                           0)))))

  (invariant end-detaches-all
    "UV the end of a run, 2: after the end no link is other than :detached."
    (or (not ended) (forall views (lambda (k) (= (get link k) :detached)))))

  (invariant only-own-nodes
    "V9: no event is applied to a node that is not in the sender's tree."
    (= strays 0))

  (invariant readers-change-nothing
    "V25, V26: a view that may only read never changes the value."
    (forall readers (lambda (k) (not (in k writers)))))

  (invariant mirror-per-class-in-use
             "UV mirrors: the mirror of a class is there exactly while a view of it is."
             (iff (in :compact mirrors)
                  (exists views (lambda (k) (and (/= (get link k) :detached) (compact-p k))))))

  ;; ---- scenarios (reached by simulating against their negation) ----

  (def answered-with ((s status)) (:returns bool)
    (> (length (select last-results (lambda (r) (= r s)))) 0))

  (val back "The last action brought a view back, with an outbox."
    (and (/= asked 0) (> (length last-results) 0)))

  (val saw-outside (and back (answered-with :refused-gone) mounted (= field-at 1)))
  (val saw-denied (answered-with :refused-denied))
  (val saw-stale-value
    (and back (answered-with :refused-stale) (= (field (nth (get frames asked) 0) kind) :ops)))
  (val saw-two-values
    (exists views (lambda (k) (exists (to 0 (- (length (get frames k)) 1))
                                      (lambda (i) (> (length (field (nth (get frames k) i) told)) 1))))))
  (val saw-fresh-field
       (and (/= asked 0) (get sees asked) (= (get shape asked) :panel) (> value 0)
            (= (field (nth (get frames asked) 0) kind) :ops)
            (= (length (field (nth (get frames asked) 0) told)) 0)
            (field (nth (get frames asked) 0) touched)))
  (val saw-owed-while-away
    (and (/= asked 0) (> (length (field (nth (get frames asked) 0) told)) 0)))
  (val saw-tree-frame
    (and back (= (field (nth (get frames asked) 0) kind) :tree)))
  (val saw-end-with-away
    (and ended (exists used (lambda (k) (and (= (length (get frames k)) 0) (< (get view-commit k) commit)
                                             (get sees k))))))
  (val saw-mirror-dropped
    (and (not ended) (not (in :compact mirrors)) (exists used (lambda (k) (compact-p k)))))
  (val saw-silent-report
    (and (= last-results (list :applied)) (not made-commit)))
  (val saw-mirror-echo "A value reported in the :COMPACT mirror is a commit for its other view alone."
       (and made-commit (not mounted)
            (exists views (lambda (k) (and (/= (get reported k) 0) (compact-p k))))))

  (:spec-only
   (action faulty-init
     (nondet (f (one-of (set :frame-skipped :idle-frame :echo-lost :echo-to-reporter :end-keeps-away
                             :outside-applied :denied-applied :mirror-kept)))
       (setf commit 1 ended nil value 0 panel-on t place :in-panel field-at 1
             full-change (rec (at-commit 0) (authors (set)))
             mini-change (rec (at-commit 0) (authors (set)))
             mirrors (set :whole)
             used (set)
             link (map-of ((k views)) :detached)
             shape (map-of ((k views)) :whole)
             view-commit (map-of ((k views)) 0)
             sees (map-of ((k views)) nil)
             shown (map-of ((k views)) 0)
             conflict (set)
             owed (map-of ((k views)) (rec (touched nil) (told (list)) (fresh nil)))
             outbox (map-of ((k views)) (list))
             reports (map-of ((k views)) 0)
             frames (map-of ((k views)) (list))
             last-results (list)
             asked 0
             reported (map-of ((k views)) 0)
             made-commit nil writers (set) strays 0
             fault f)))

   (action step
     (nondet (v (one-of views))
       (nondet (u (one-of views))
         (nondet (x (one-of (to 1 2)))
           (nondet (y (one-of (to 1 2)))
             (nondet (how (one-of (set :whole :panel :compact)))
               (any (attach-view v how) (drop-view v) (return-view v) (close-view v)
                    (report v x) (race v u x y)
                    commit-title commit-mini toggle-panel move-field (commit-value x) quit)))))))
   (action away-step
           "The same model with only the actions a trip away needs, so that a random run makes more of them."
           (nondet (v (one-of views))
                   (nondet (x (one-of (to 1 2)))
                           (nondet (how (one-of (set :whole :panel :compact)))
                                   (any (attach-view v how) (drop-view v) (return-view v) (report v x)
                                        move-field commit-title (commit-value x))))))

   (run the-reporter-gets-no-echo-test
     (expect (then (then (then init (attach-view 1 :whole)) (attach-view 2 :panel)) (report 1 2))
             (and (= commit 2)
                  (= (get frames 1) (list (rec (kind :ops) (at-commit 2) (touched nil) (told (list)))))
                  (= (get frames 2) (list (rec (kind :ops) (at-commit 2) (touched t) (told (list 2))))))))
   (run the-last-report-of-a-batch-wins-test
     (expect (then (then (then init (attach-view 1 :whole)) (attach-view 2 :whole)) (race 1 2 1 2))
             (and (= commit 2) (= value 2) (= (get shown 1) 2)
                  (= (field (nth (get frames 1) 0) told) (list 2))
                  (= (field (nth (get frames 2) 0) told) (list)))))
   (run another-mirror-learns-through-the-model-test
     (expect (then (then (then init (attach-view 1 :compact)) (attach-view 2 :panel)) (report 1 2))
             (and (= commit 2) (= (get shown 2) 2) (= (field (nth (get frames 2) 0) told) (list 2)))))
   (run a-node-outside-the-subtree-is-gone-test
     (expect (then (then (then (then (then init (attach-view 1 :panel)) (drop-view 1)) (report 1 1)) move-field)
                   (return-view 1))
             (and (= last-results (list :refused-gone)) (= strays 0) (not (get sees 1)))))
   (run a-reader-is-denied-test
     (expect (then (then init (attach-view 3 :whole)) (report 3 1))
             (and (= last-results (list :refused-denied)) (= value 0) (= commit 1) (in 3 conflict))))
   (run a-quiet-mirror-makes-no-commit-test
     (expect (then (then init (attach-view 1 :whole)) commit-mini)
             (and (= commit 1) (= (get frames 1) (list)))))
   (run the-end-empties-and-detaches-test
     (expect (then (then (then (then init (attach-view 1 :whole)) (attach-view 2 :compact)) (drop-view 2)) quit)
             (and ended (= (get link 1) :detached) (= (get link 2) :detached)
                  (= (field (nth (get frames 1) 0) kind) :end) (= (length (get frames 2)) 0) (get sees 2))))))
