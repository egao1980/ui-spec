(in-package #:ui-spec.wire-model)

;;; The wire between a run and one view, as one DEFSPEC. Source of truth: cl-stack
;;; docs/capabilities/ui.md, "UW contract", its run end and the rules a view
;;; follows (cited as rule <n>), and UD decision 9 for the acknowledgements.
;;; Left out, for UI-VIEWS-MODEL and UI-RUN-MODEL have them or they are no
;;; matter of order: several views, access, refusals, `bye`, the end of a run,
;;; restoration, facts, versions, credentials and a value a view reports.
;;;
;;; The tree has a title, a button with a run-independent key path, and a secret
;;; field. The button is there or not; NODE is which birth of it is mounted, 0
;;; for none. A click changes nothing in the tree: what it did is in TIMES.
;;;
;;; A channel is two queues, TO-RUN and TO-VIEW, each in order. An end takes all
;;; that waits for it in one pump. CUT loses what is in flight, and both ends
;;; learn of it before anything else happens. LOSE-FRAME takes the newest frame
;;; out of TO-VIEW: no channel may do that, and rules 1 and `from` are what a view
;;; has against it.
;;;
;;; FORGET is the run dropping the results it remembers, up to what the view
;;; acknowledged; nothing outside the run can tell that it did.
;;;
;;; A verdict is what the run says of an event. :LOCAL-GONE is the view's own.

(defparameter *invariants*
  '(at-most-once no-early-seen quiet-is-settled same-commit-same-tree asks-once no-secret-on-the-wire
    counts-from-what-it-has)
  "The invariants of UI-WIRE-MODEL.")

(defparameter *faults*
  '((:watermark-ignored . at-most-once) (:forgets-unacked . at-most-once)
    (:replays-to-new-run . at-most-once) (:seen-early . no-early-seen)
    (:outbox-dropped . quiet-is-settled) (:gap-applied . same-commit-same-tree)
    (:asks-again . asks-once) (:secret-told . no-secret-on-the-wire))
  "Fault -> the invariant that catches it.")

(defparameter *as-built*
  '((:counts-from-handed . counts-from-what-it-has))
  "Where ui-wire 0.9.0 leaves the contract: what it does -> the invariant that breaks. AS-BUILT-INIT
is the model that does so too.")

(defparameter *scenarios*
  '((:acked . "not(sawAcked)") (:repeated . "not(sawRepeated)") (:gap . "not(sawGap)")
    (:resynced . "not(sawResynced)") (:readdressed . "not(sawReaddressed)")
    (:gone-with-run . "not(sawGoneWithRun)") (:gone-in-new-tree . "not(sawGoneInNewTree)")
    (:cut-before-welcome . "not(sawCutBeforeWelcome)") (:tree-again . "not(sawTreeAgain)")
    (:stale . "not(sawStale)"))
  "Scenario name -> the Quint expression whose violation is a trace that reaches it.")

(defparameter *away*
  '(:watermark-ignored :forgets-unacked :replays-to-new-run :seen-early :outbox-dropped
    :acked :repeated :readdressed :gone-with-run :stale)
  "The faults and scenarios that need an event on its way: they are looked for with AWAY-STEP.")

(defspec ui-wire-model
    (:module "UiWire"
     :accessor-prefix "uw-"
     :doc "The wire between a ui-protocol run and one view (UW contract): acknowledgements, from and seen, resync, a new run."
     :instance ("UiWireTest"
                (max-events 3)
                (in-order (list 1 2 3))
                (max-commit 6)
                (max-run 2)
                (history 2)))

  (const max-events int)
  (const in-order (list int))
  (const max-commit int)
  (const max-run int)
  (const history int)

  (type link (or :away :connecting :connected :detached))
  (type tag (or :hello :events :ack :resync :welcome :tree :ops :results))
  (type status (or :unused :waiting :sent :answered))
  (type verdict (or :no-verdict :applied :refused-gone :refused-stale :refused-acked :local-gone))
  (type fault (or :none :watermark-ignored :forgets-unacked :replays-to-new-run :seen-early
                  :outbox-dropped :gap-applied :asks-again :secret-told :counts-from-handed))
  ;; MADE: the commit the event was made at, 0 for none; AIMED: the birth of its button
  (type event (rec (id int) (made int) (aimed int)))
  (type answer (rec (id int) (verdict verdict)))
  ;; Every message in one shape. RUN and COMMIT of a hello, COMMIT and SEEN (the
  ;; results) of an ack, COMMIT of a resync, RUN of a welcome. A frame has COMMIT,
  ;; FROM, SEEN, and what it says of the title (0: nothing) and of the button
  ;; (-1: nothing, 0: it is not there).
  (type message (rec (tag tag) (of-run int) (commit int) (from int) (seen int) (title int) (node int)
                     (events (list event)) (answers (list answer))))
  (type prefix (rec (kept (list message)) (left int)))
  (type run-side (rec (known bool) (link link) (acked int) (acked-commit int) (handed int) (judged-to int)
                      (memory (map int verdict)) (times (map int int))
                      (out (list message)) (answers (list answer))))
  (type view-side (rec (link link) (of-run int) (commit int) (title int) (node int)
                       (synced bool) (asked bool) (moved bool) (news bool) (early bool)
                       (status (map int status)) (verdict (map int verdict))
                       (made (map int int)) (aimed (map int int))
                       (out (list message))))

  ;; the run
  (var run-id int)
  (var commit int)
  (var title int)
  (var node int)
  (var births int)
  (var title-at int)
  (var node-at int)
  (var secrets int)
  ;; the run end: whether it knows the view, the link it sees, the watermark, and
  ;; the results the run remembers
  (var known bool)
  (var link link)
  (var acked int)
  (var acked-commit int)
  (var judged-to int "The highest event id of the view the run judged: what a frame's SEEN says. No watermark raises it.")
  (var handed int "The commit of the last frame the run gave the channel. The contract has no use for it: see AS-BUILT-INIT.")
  (var memory (map int verdict))
  ;; the channel
  (var to-run (list message))
  (var to-view (list message))
  ;; the view end
  (var view-link link)
  (var view-run int)
  (var view-commit int)
  (var view-title int)
  (var view-node int)
  (var synced bool)
  (var asked bool)
  (var moved bool)
  (var status (map int status))
  (var verdict (map int verdict))
  (var made (map int int))
  (var aimed (map int int))
  ;; what the last pump of the run answered, and whether a secret was ever sent
  (var answers (list answer))
  (var leaked bool)
  ;; ghosts: how often an event was applied, in any run; the events first sent on
  ;; this channel; a frame that had seen an event whose result was not there yet;
  ;; the newest frame lost on this channel
  (var times (map int int))
  (var first-here (set int))
  (var early bool)
  (var lost int)
  (var fault fault)

  (val ids (to 1 max-events))
  (val blank
    (rec (tag :ack) (of-run 0) (commit 0) (from 0) (seen 0) (title 0) (node -1) (events (list)) (answers (list))))

  (def all-sent ((m (map int status))) (:returns (set int))
    (filter ids (lambda (i) (= (get m i) :sent))))
  (def all-waiting ((m (map int status))) (:returns (set int))
    (filter ids (lambda (i) (= (get m i) :waiting))))

  (def settled ((m (map int status)))
    "Rule 9: the highest id N such that the view holds a result for every id up to N."
    (:returns int)
    (size (filter ids (lambda (i) (forall (to 1 i) (lambda (j) (= (get m j) :answered)))))))

  ;; ---- the run end ----

  (def frame-from ((c int) (seen int))
    "What UI-RESYNC answers from commit C: the ops while the run keeps every commit after it, else the tree (also from 0)."
    (:returns message)
    (if (and (> c 0) (>= c (- commit history)))
        (rec (tag :ops) (of-run 0) (commit commit) (from c) (seen seen)
             (title (if (> title-at c) title 0)) (node (if (> node-at c) node -1))
             (events (list)) (answers (list)))
        (rec (tag :tree) (of-run 0) (commit commit) (from 0) (seen seen) (title title) (node node)
             (events (list)) (answers (list)))))

  (def judged ((r run-side) (e event))
    "One event: the watermark first, then what the run remembers, then the event rules (:gone at 10, :stale at 20)."
    (:returns verdict)
    (if (and (<= (field e id) (field r acked)) (/= fault :watermark-ignored))
        :refused-acked
        (if (/= (get (field r memory) (field e id)) :no-verdict)
            (get (field r memory) (field e id))
            (if (or (= node 0) (/= (field e aimed) node))
                :refused-gone
                (if (and (> (field e made) 0) (< (field e made) (- commit history)))
                    :refused-stale
                    :applied)))))

  (def deliver ((r run-side) (e event)) (:returns run-side)
       (let ((v (judged r e)))
         (let ((fresh (and (/= v :refused-acked) (= (get (field r memory) (field e id)) :no-verdict))))
           (with (with (with (with r answers (append (field r answers) (rec (id (field e id)) (verdict v))))
                             memory (if fresh (put (field r memory) (field e id) v) (field r memory)))
                       times (if (and fresh (= v :applied))
                                 (put (field r times) (field e id) (+ (get (field r times) (field e id)) 1))
                                 (field r times)))
                 judged-to (if (and fresh (> (field e id) (field r judged-to))) (field e id) (field r judged-to))))))

  (def say-to-view ((r run-side) (m message)) (:returns run-side)
    (with r out (append (field r out) m)))

  (def take ((r run-side) (m message))
    "The run end handles one message."
    (:returns run-side)
    (match (field m tag)
      (:hello
       ;; A view of this run is back, from the commit it says or acknowledged. A hello that
       ;; names another run is a new view, whatever the run had under its id.
       (let ((back (and (field r known) (or (= (field m of-run) 0) (= (field m of-run) run-id)))))
         (let ((base (if (not back)
                         0
                         (if (/= (field m commit) 0)
                             (field m commit)
                             (if (and (= (field r acked-commit) 0) (= fault :counts-from-handed))
                                 (field r handed)
                                 (field r acked-commit)))))
               (memory-now (if back (field r memory) (map-of ((i ids)) :no-verdict)))
               (acked-now (if back (field r acked) 0))
               (judged-now (if back (field r judged-to) 0)))
           (rec (known t) (link :connected) (acked acked-now)
                (acked-commit (if back (field r acked-commit) 0)) (handed commit)
                (judged-to judged-now)
                (memory memory-now) (times (field r times))
                (out (append (append (field r out) (with (with blank tag :welcome) of-run run-id))
                             (frame-from base judged-now)))
                (answers (field r answers))))))
      (:events
       (let ((after (foldl (field m events) (with r answers (list)) (lambda (acc e) (deliver acc e)))))
         (with (say-to-view after (with (with blank tag :results) answers (field after answers)))
               answers (foldl (field after answers) (field r answers) (lambda (l a) (append l a))))))
      (:ack
       (with (with r acked (if (> (field m seen) (field r acked)) (field m seen) (field r acked)))
             acked-commit (if (> (field m commit) (field r acked-commit))
                              (field m commit)
                              (field r acked-commit))))
      (:resync
       (say-to-view r (frame-from (field m commit) (field r judged-to))))
      (_ r)))

  ;; ---- the view end ----

  (def answer-event ((w view-side) (i int) (v verdict))
    "A result is taken once."
    (:returns view-side)
    (if (= (get (field w status) i) :sent)
        (with (with (with w status (put (field w status) i :answered))
                    verdict (put (field w verdict) i v))
              news t)
        w))

  (def address-again ((w view-side))
    "Rule 7: the tree of a new run is here. What was sent is gone with the old run; what waits goes to the button of the new tree, with no commit, or is gone."
    (:returns view-side)
    (if (not (field w moved))
        w
        (let ((there (/= (field w node) 0)))
          (let ((gone (filter ids (lambda (i)
                                    (or (and (= (get (field w status) i) :sent) (/= fault :replays-to-new-run))
                                        (and (= (get (field w status) i) :waiting) (not there)
                                             (/= fault :outbox-dropped)))))))
            (rec (link (field w link)) (of-run (field w of-run)) (commit (field w commit))
                 (title (field w title)) (node (field w node))
                 (synced (field w synced)) (asked (field w asked)) (moved (= fault :outbox-dropped))
                 (news (field w news)) (early (field w early))
                 (status (map-of ((i ids))
                           (if (in i gone) :answered (get (field w status) i))))
                 (verdict (map-of ((i ids))
                            (if (in i gone) :local-gone (get (field w verdict) i))))
                 (made (map-of ((i ids))
                         (if (or (= (get (field w status) i) :answered) (in i gone)) (get (field w made) i) 0)))
                 (aimed (map-of ((i ids))
                          (if (or (= (get (field w status) i) :answered) (in i gone))
                              (get (field w aimed) i)
                              (field w node))))
                 (out (field w out)))))))

  (def events-in ((w view-side) (which (set int))) (:returns (list event))
    (foldl in-order (list)
           (lambda (l i) (if (in i which)
                             (append l (rec (id i) (made (get (field w made) i)) (aimed (get (field w aimed) i))))
                             l))))

  (def replay-outbox ((w view-side))
    "Rule 6: on the first frame of a channel, the events with no result under their ids, then the outbox."
    (:returns view-side)
    (if (field w synced)
        w
        (let ((sent (all-sent (field w status)))
              (waiting (all-waiting (field w status))))
          (let ((events (foldl (events-in w (if (= fault :outbox-dropped) (if (field w moved) (set) waiting) waiting))
                               (events-in w sent)
                               (lambda (l e) (append l e)))))
            (with (with (with w synced t)
                        status (map-of ((i ids)) (if (in i waiting) :sent (get (field w status) i))))
                  out (if (= (length events) 0)
                          (field w out)
                          (append (field w out) (with (with blank tag :events) events events))))))))

  (def show ((w view-side) (m message))
    "The frame fits: the view has its commit from now on."
    (:returns view-side)
    (let ((shown (rec (link (field w link)) (of-run (field w of-run)) (commit (field m commit))
                      (title (if (= (field m title) 0) (field w title) (field m title)))
                      (node (if (= (field m node) -1) (field w node) (field m node)))
                      (synced (field w synced)) (asked nil) (moved (field w moved)) (news t)
                      (early (or (field w early)
                                 (exists first-here (lambda (i) (and (<= i (field m seen))
                                                                     (= (get (field w status) i) :sent))))))
                      (status (field w status)) (verdict (field w verdict))
                      (made (field w made)) (aimed (field w aimed)) (out (field w out)))))
      (if (= fault :outbox-dropped)
          (with (replay-outbox (address-again shown)) moved nil)
          (replay-outbox (address-again shown)))))

  (def hear ((w view-side) (m message))
    "The view handles one message (rules 1, 6 and 7)."
    (:returns view-side)
    (match (field m tag)
      (:welcome
       (let ((other (and (/= (field w of-run) 0) (/= (field w of-run) (field m of-run)))))
         (with (with (with (with w link :connected) of-run (field m of-run))
                     moved (or other (field w moved)))
               commit (if other 0 (field w commit)))))
      (:tree (show w m))
      (:ops
       (if (or (and (/= (field w commit) 0) (= (field m from) (field w commit))) (= fault :gap-applied))
           (show w m)
           (if (and (/= (field w commit) 0) (<= (field m commit) (field w commit)))
               w
               (if (and (field w asked) (/= fault :asks-again))
                   w
                   (with (with w asked t)
                         out (append (field w out)
                                     (with (with blank tag :resync) commit (field w commit))))))))
      (:results
       (foldl (field m answers) w (lambda (acc a) (answer-event acc (field a id) (field a verdict)))))
      (_ w)))

  (def acknowledge ((w view-side))
    "Rule 9: one ack after what was handled together."
    (:returns view-side)
    (if (field w news)
        (with w out (append (field w out)
                            (with (with (with blank tag :ack) commit (field w commit))
                                  seen (settled (field w status)))))
        w))

  ;; ---- a commit of the program ----

  (def in-flight
      () "The highest event id on its way to the run."
    (:returns int)
    (fold (all-sent status) 0 (lambda (acc i) (if (> i acc) i acc))))

  (def commit-frame ((new-title int) (new-node int))
    "The frame of the commit being made; the link is connected."
    (:returns (list message))
    (if (= link :connected)
        (append to-view
                (rec (tag :ops) (of-run 0) (commit (+ commit 1)) (from commit)
                     (seen (if (and (= fault :seen-early) (> in-flight acked))
                               in-flight
                               judged-to))
                     (title new-title) (node new-node) (events (list)) (answers (list))))
        to-view))

  (action init
    (setf run-id 1 commit 1 title 1 node 1 births 1 title-at 1 node-at 1 secrets 0
          known nil link :detached acked 0 acked-commit 0 handed 0 judged-to 0
          memory (map-of ((i (to 1 max-events))) :no-verdict)
          to-run (list) to-view (list)
          view-link :away view-run 0 view-commit 0 view-title 0 view-node 0
          synced nil asked nil moved nil
          status (map-of ((i (to 1 max-events))) :unused)
          verdict (map-of ((i (to 1 max-events))) :no-verdict)
          made (map-of ((i (to 1 max-events))) 0)
          aimed (map-of ((i (to 1 max-events))) 0)
          answers (list) leaked nil
          times (map-of ((i (to 1 max-events))) 0)
          first-here (set) early nil lost 0
          fault :none))

  ;; ---- the channel ----

  (def all-but-last ((l (list message))) (:returns (list message))
       (field (foldl l (rec (kept (list)) (left (- (length l) 1)))
                     (lambda (acc m)
                       (if (= (field acc left) 0)
                           acc
                           (rec (kept (append (field acc kept) m)) (left (- (field acc left) 1))))))
              kept))
  (action connect ()
    "The view says hello on a new channel, with its commit and the run it knows (rule 5)."
    (:guard (= view-link :away))
    (setf view-link :connecting synced nil asked nil lost 0 first-here (set)
          to-run (append to-run (with (with (with blank tag :hello) of-run view-run) commit view-commit))
          answers (list)))

  (action cut ()
    "The channel breaks; what is in flight is lost."
    (:guard (/= view-link :away))
    (setf view-link :away synced nil asked nil lost 0 first-here (set)
          link (if (= link :connected) :away link)
          to-run (list) to-view (list) answers (list)))

  (action lose-frame ()
    "The newest message to the view is a frame, and it is lost."
    (:guard (> (length to-view) 0)
            (in (field (nth to-view (- (length to-view) 1)) tag) (set :tree :ops)))
    (setf lost (field (nth to-view (- (length to-view) 1)) commit)
          to-view (all-but-last to-view)
          answers (list)))

  (action pump-run ()
    "The run end handles all that waits for it."
    (:guard (> (length to-run) 0))
    (let ((r (foldl to-run
                    (rec (known known) (link link) (acked acked) (acked-commit acked-commit) (handed handed)
                         (judged-to judged-to)
                         (memory memory) (times times) (out to-view) (answers (list)))
                    (lambda (acc m) (take acc m)))))
      (setf known (field r known) link (field r link)
            acked (field r acked) acked-commit (field r acked-commit) handed (field r handed)
            judged-to
            (field r judged-to)
            memory (field r memory) times (field r times)
            to-run (list) to-view (field r out) answers (field r answers))))

  (action pump-view ()
    "The view handles all that waits for it, and acknowledges once."
    (:guard (> (length to-view) 0))
    (let ((w (acknowledge
              (foldl to-view
                     (rec (link view-link) (of-run view-run) (commit view-commit) (title view-title) (node view-node)
                          (synced synced) (asked asked) (moved moved) (news nil) (early early)
                          (status status) (verdict verdict) (made made) (aimed aimed) (out to-run))
                     (lambda (acc m) (hear acc m))))))
      (setf view-link (field w link) view-run (field w of-run) view-commit (field w commit)
            view-title (field w title) view-node (field w node)
            synced (field w synced) asked (field w asked) moved (field w moved) early (field w early)
            status (field w status) verdict (field w verdict) made (field w made) aimed (field w aimed)
            to-run (field w out) to-view (list) answers (list))))

  ;; ---- the view ----

  (action fire ((i int))
          "Rule 3: a click gets the next id. Connected it is sent at once, away it waits. It waits too
between the welcome and the frame, for rule 6 sends the outbox after that frame and in order."
          (:guard (in i ids) (= (get status i) :unused)
                  (or (= i 1) (/= (get status (- i 1)) :unused))
                  (/= view-node 0) (/= view-link :connecting))
          (let ((e (rec (id i) (made view-commit) (aimed view-node))))
            (setf status (put status i (if synced :sent :waiting))
                  made (put made i view-commit)
                  aimed (put aimed i view-node)
                  first-here (if synced (union first-here (set i)) first-here)
                  to-run (if synced
                             (append to-run (with (with blank tag :events) events (list e)))
                             to-run)
                  answers (list))))

  (action resend ((i int))
    "The view sends an event again under its id: also one it holds the result of."
    (:guard (in i ids) synced (= view-run run-id)
            (in (get status i) (set :sent :answered)) (/= (get verdict i) :local-gone))
    (setf to-run (append to-run (with (with blank tag :events)
                                      events (list (rec (id i) (made (get made i)) (aimed (get aimed i))))))
          answers (list)))

  ;; ---- the program and its host ----

  (def handed-after ((c int)) (:returns int)
       (if (= link :connected) c handed))
  (action commit-title ()
          (:guard (< commit max-commit))
          (setf commit (+ commit 1) title (+ commit 1) title-at (+ commit 1)
                handed (handed-after (+ commit 1))
                to-view (commit-frame (+ commit 1) -1) answers (list)))

  (action toggle-node ()
    "The button goes, or comes back as another node at the same key path."
    (:guard (< commit max-commit))
    (let ((new (if (= node 0) (+ births 1) 0)))
      (setf commit (+ commit 1) node new node-at (+ commit 1)
            births (if (= node 0) (+ births 1) births)
            handed (handed-after (+ commit 1))
            to-view (commit-frame 0 new) answers (list))))

  (action commit-secret ()
    "The value of the secret field changes: a commit like any other, whose frame says nothing of it."
    (:guard (< commit max-commit))
    (setf commit (+ commit 1) secrets (+ secrets 1)
          leaked (or leaked (and (= fault :secret-told) (= link :connected)))
          handed (handed-after (+ commit 1))
          to-view (commit-frame 0 -1) answers (list)))

  (action forget ()
    "The run forgets results; it may forget those the view acknowledged (UD decision 9)."
    (:guard (exists ids (lambda (i) (/= (get memory i) :no-verdict))))
    (setf memory (map-of ((i ids))
                   (if (or (<= i acked) (= fault :forgets-unacked)) :no-verdict (get memory i)))
          answers (list)))

  (action restart-run ()
    "The host starts another run of the program. The channel to the old one is gone."
    (:guard (< run-id max-run))
    (setf run-id (+ run-id 1) commit 1 title 1 node 1 births 1 title-at 1 node-at 1 secrets 0
          known nil link :detached acked 0 acked-commit 0 handed 0 judged-to 0
          memory (map-of ((i ids)) :no-verdict)
          to-run (list) to-view (list)
          view-link :away synced nil asked nil lost 0 first-here (set)
          answers (list)))

  ;; ---- invariants ----

  (invariant at-most-once
    "UD events, UW acks: no event is applied twice, also not when the run forgot its result or another run took its place."
    (forall ids (lambda (i) (<= (get times i) 1))))

  (invariant no-early-seen
    "UW events: the result of an event is there no later than the first frame that has seen it."
    (not early))

  (val quiet "Connected, with nothing in flight and no frame lost."
    (and (= view-link :connected) (= link :connected) (= lost 0)
         (= (length to-run) 0) (= (length to-view) 0)))

  (invariant quiet-is-settled
    "Rules 1, 6 and 7: once nothing is in flight the view has the run's commit and a result for every event."
    (or (not quiet)
        (and (= view-commit commit) (= view-run run-id)
             (forall ids (lambda (i) (in (get status i) (set :unused :answered)))))))

  (invariant same-commit-same-tree
    "Rule 1: a view on the run's commit shows the run's tree, whatever was lost on the way."
    (or (/= view-run run-id) (/= view-commit commit)
        (and (= view-title title) (= view-node node))))

  (invariant counts-from-what-it-has
             "UW attach, step 3: a returning view that says no commit and acknowledged none gets the tree. Ops
from another commit do not fit it."
             (or (/= view-commit 0) (/= lost 0) (< (length to-view) 2)
                 (/= (field (nth to-view 0) tag) :welcome)
                 (= (field (nth to-view 1) tag) :tree)))
  (invariant asks-once
    "Rule 1: one resync until a frame applies."
    (<= (length (select to-run (lambda (m) (= (field m tag) :resync)))) 1))

  (invariant no-secret-on-the-wire
    "Secrets: no frame has the value of a secret field."
    (not leaked))

  ;; ---- scenarios (reached by simulating against their negation) ----

  (def answered-with ((v verdict)) (:returns bool)
    (> (length (select answers (lambda (a) (= (field a verdict) v)))) 0))

  (val saw-acked (answered-with :refused-acked))
  (val saw-repeated "An event that was applied before is answered again, and not by the watermark."
    (exists ids (lambda (i) (and (= (get status i) :sent) (not (in i first-here)) (> (get times i) 0)
                                 (> (length (select answers (lambda (a) (= (field a id) i)))) 0)))))
  (val saw-gap (and asked (> (length to-run) 0)))
  (val saw-resynced "The answer to a resync is on its way: ops from where the view is."
    (and asked (> (length to-view) 0) (= view-link :connected)
         (= (field (nth to-view (- (length to-view) 1)) tag) :ops)
         (= (field (nth to-view (- (length to-view) 1)) from) view-commit)))
  (val saw-readdressed "An event made in the old run was applied in the new one."
    (and (= run-id 2) (exists ids (lambda (i) (and (= (get verdict i) :applied) (= (get made i) 0))))))
  (val saw-gone-with-run (exists ids (lambda (i) (and (= (get verdict i) :local-gone) (= (get times i) 1)))))
  (val saw-gone-in-new-tree
    (and (= view-node 0) (exists ids (lambda (i) (= (get verdict i) :local-gone)))))
  (val saw-cut-before-welcome (and known (= view-run 0) (= view-link :away)))
  (val saw-tree-again "The run no longer keeps what the view missed."
    (and (= view-link :connecting) (> (length to-view) 1) (= view-run run-id)
         (= (field (nth to-view 1) tag) :tree) (> view-commit 0)))
  (val saw-stale (answered-with :refused-stale))

  (:spec-only
   (action start-with ((f fault))
           (setf run-id 1 commit 1 title 1 node 1 births 1 title-at 1 node-at 1 secrets 0
                 known nil link :detached acked 0 acked-commit 0 handed 0 judged-to 0
                 memory (map-of ((i (to 1 max-events))) :no-verdict)
                 to-run (list) to-view (list)
                 view-link :away view-run 0 view-commit 0 view-title 0 view-node 0
                 synced nil asked nil moved nil
                 status (map-of ((i (to 1 max-events))) :unused)
                 verdict (map-of ((i (to 1 max-events))) :no-verdict)
                 made (map-of ((i (to 1 max-events))) 0)
                 aimed (map-of ((i (to 1 max-events))) 0)
                 answers (list) leaked nil
                 times (map-of ((i (to 1 max-events))) 0)
                 first-here (set) early nil lost 0
                 fault f))
   (action faulty-init
           (nondet (f (one-of (set :watermark-ignored :forgets-unacked :replays-to-new-run :seen-early
                                   :outbox-dropped :gap-applied :asks-again :secret-told)))
                   (start-with f)))
   (action as-built-init
           "ui-wire 0.9.0: for a view that says no commit and acknowledged none, the run counts from the
last frame it sent. The view may never have got it, and has to ask."
           (start-with :counts-from-handed))

   (action step
     (nondet (i (one-of (to 1 max-events)))
       (any connect cut lose-frame pump-run pump-view (fire i) (resend i) forget
            commit-title toggle-node commit-secret restart-run)))

   (action away-step
     "The same model with fewer kinds of commit and no lost frame, so that a random run has more events on their way."
     (nondet (i (one-of (to 1 max-events)))
       (any connect cut pump-run pump-view (fire i) (resend i) forget commit-title restart-run)))

   (run an-acked-event-is-refused-test
     (expect (then (then (then (then (then (then (then (then (then (then init connect) pump-run) pump-view) (fire 1))
                                           pump-run) pump-view) pump-run) forget) (resend 1)) pump-run)
             (and (= acked 1) (= (get times 1) 1) (= (get verdict 1) :applied)
                  (= answers (list (rec (id 1) (verdict :refused-acked)))))))
   (run a-lost-frame-is-asked-for-test
     (expect (then (then (then (then (then (then (then (then (then init connect) pump-run) pump-view) commit-title)
                                     lose-frame) commit-secret) pump-view) pump-run) pump-view)
             (and (= view-commit 3) (= view-title 2) (not asked))))
   (run an-outbox-moves-to-the-new-run-test
     (expect (then (then (then (then (then (then (then (then (then init connect) pump-run) pump-view) cut) (fire 1))
                                     restart-run) connect) pump-run) pump-view)
             (and (= view-run 2) (= (get status 1) :sent) (= (get made 1) 0))))))
