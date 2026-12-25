;;;; tests/concurrency-test.lisp
;;;;
;;;; Cases for overlapping pool operations, shutdown, and waiting on a worker.
;;;; Semaphores hold specific operation orderings. The suite also checks that
;;;; specs/concurrency-fixtures.lisp catches deliberately wrong implementations.
;;;; The generated properties are in specs/concurrency.lisp.

(defpackage #:cl-mcp/tests/concurrency-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/specs/concurrency-fixtures
                #:+in-flight-kinds+
                #:run-shutdown-scenario
                #:shutdown-scenario-violations
                #:run-late-scenario
                #:+late-kinds+
                #:run-concurrent-plan
                #:concurrency-violation-kinds
                #:with-concurrent-pool
                #:ended-p)
  (:import-from #:cl-mcp/specs/pool-fixtures
                #:with-fake-pool
                #:run-pending-work)
  (:import-from #:cl-mcp/specs/request-fixtures
                #:with-fake-worker
                #:start-request
                #:request-result
                #:hold
                #:release
                #:await-received
                #:await-phase
                #:received-p
                #:fake-server-dropped-p
                #:result-text
                #:execution-status)
  (:import-from #:cl-mcp/src/pool
                #:get-or-assign-worker
                #:shutdown-pool
                #:initialize-pool
                #:pool-capacity-exceeded)
  (:import-from #:cl-mcp/src/proxy
                #:proxy-to-worker
                #:cancel-request)
  (:import-from #:cl-mcp/src/state
                #:*current-session-id*)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/worker-client
                #:worker-state))

(in-package #:cl-mcp/tests/concurrency-test)

(defmacro %ledger-value (accessor ledger)
  "Read ACCESSOR of the concurrency LEDGER under its lock."
  `(bt:with-lock-held ((cl-mcp/specs/concurrency-fixtures::ledger-lock ,ledger))
     (,accessor ,ledger)))

(defun %gate-spawns (ledger)
  "Gate every spawn from now on; return the gate."
  (cl-mcp/specs/concurrency-fixtures::%gate-spawns ledger))

(defun %await (predicate &key (within 10))
  "Wait until PREDICATE holds, up to WITHIN seconds."
  (cl-mcp/specs/concurrency-fixtures::%await predicate :within within))

(defun %spawns-begun (ledger)
  "How many spawns LEDGER saw begin."
  (cl-mcp/specs/concurrency-fixtures::%spawns-begun ledger))

(defun %mark-dead (ledger worker)
  "WORKER's fake process dies."
  (bt:with-lock-held ((cl-mcp/specs/concurrency-fixtures::ledger-lock ledger))
    (setf (gethash worker (cl-mcp/specs/concurrency-fixtures::ledger-dead ledger)) t)))

(defun %history (session)
  "SESSION's crash history, as the circuit breaker counts it."
  (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
    (copy-list (gethash session cl-mcp/src/pool::*crash-history*))))

;;; ------------------------------------------------------------------------
;;; Shutdown with each kind of work in flight

(deftest a-shutdown-leaves-nothing-behind-whatever-is-in-flight
  (dolist (kind +in-flight-kinds+)
    (let ((violations (shutdown-scenario-violations
                       (run-shutdown-scenario
                        (list :in-flight (list kind) :release-order (list kind)
                              :late-acquire t)))))
      (ok (null violations) (format nil "~(~A~)~@[: ~S~]" kind violations))))
  (testing "and with all of it in flight at once, in either order"
    (dolist (order (list +in-flight-kinds+ (reverse +in-flight-kinds+)))
      (let ((violations (shutdown-scenario-violations
                         (run-shutdown-scenario
                          (list :in-flight +in-flight-kinds+ :release-order order
                                :late-acquire t)))))
        (ok (null violations) (format nil "~S~@[: ~S~]" order violations))))))

;;; ------------------------------------------------------------------------
;;; The checks catch wrong implementations

(defun %with-replaced (symbol replacement thunk)
  "Call THUNK with SYMBOL's function replaced by REPLACEMENT."
  (let ((original (fdefinition symbol)))
    (unwind-protect
         (progn (setf (fdefinition symbol) replacement)
                (funcall thunk))
      (setf (fdefinition symbol) original))))

(defun %kinds-of-scenario (kinds)
  "The violation kinds of a shutdown scenario with KINDS in flight."
  (concurrency-violation-kinds
   (shutdown-scenario-violations
    (run-shutdown-scenario (list :in-flight kinds :release-order kinds
                                 :late-acquire nil)))))

(deftest the-shutdown-checks-catch-a-wrong-shutdown
  (testing "a shutdown that does not signal a worker waits behind its RPC"
    ;; What SHUTDOWN-POOL did before 4D: it ended each worker without the
    ;; signal RELEASE-SESSION sends, and ending one takes the stream the RPC
    ;; holds.
    (let ((cl-mcp/specs/concurrency-fixtures::*shutdown-bound-seconds* 2))
      (ok (member :shutdown-blocked
                  (%with-replaced 'cl-mcp/src/pool::%signal-worker
                                  (lambda (worker) (declare (ignore worker)) nil)
                                  (lambda () (%kinds-of-scenario '(:rpc-held))))))))
  (testing "a shutdown that does not wait returns before a spawn it owes"
    (ok (member :spawned-after-shutdown
                (%with-replaced 'cl-mcp/src/pool::%wait-for-work-in-flight
                                (lambda (seconds &optional generation)
                                  (declare (ignore seconds generation))
                                  t)
                                (lambda () (%kinds-of-scenario '(:acquire-spawn)))))))
  (testing "a worker taken out to be ended and not accounted for outlives it"
    (ok (intersection '(:ended-after-shutdown :live-after-shutdown)
                      (%with-replaced 'cl-mcp/src/pool::%begin-ending
                                      (lambda (worker) worker)
                                      (lambda () (%kinds-of-scenario '(:ending)))))))
  (testing "and the real pool passes each of those"
    (dolist (kinds '((:rpc-held) (:acquire-spawn) (:ending)))
      (ok (null (%kinds-of-scenario kinds)) (format nil "~S" kinds)))))

(deftest the-moment-checks-catch-a-worker-nobody-tracks
  ;; A worker taken out of the lists and not listed as ending is, for the
  ;; moment it takes to end it, a process nobody accounts for.
  (let ((plan (list :clients (list (loop repeat 20
                                         append '((:acquire "c0") (:release "c0")))
                                   (loop repeat 20
                                         append '((:acquire "c1") (:kill-session "c1"))))
                    :warmup 1 :max-size 4 :shutdown-after 80)))
    (ok (null (run-concurrent-plan plan)) "the real pool keeps track")
    ;; Endings slow enough for the observer to see one in progress.
    (ok (member :lost-track
                (%with-replaced 'cl-mcp/src/pool::%begin-ending
                                (lambda (worker) worker)
                                (lambda () (concurrency-violation-kinds
                                            (run-concurrent-plan
                                             (append plan '(:end-delay 0.02))))))))))

(deftest concurrent-plan-observes-idle-retirement
  (let ((plan (list :clients (list '((:idle-check) (:repl-call "other") (:repl-close "other"))
                                   (loop repeat 10
                                         append '((:acquire "c0") (:pause) (:release "c0"))))
                    :warmup 0 :max-size 3 :shutdown-after 3
                    :idle-repl-seconds 0.005d0 :require-idle-retirement t)))
    (testing "the monitor ends a dedicated worker before shutdown"
      (let ((violations (run-concurrent-plan plan)))
        (ok (null violations) (format nil "~S" violations))))
    (testing "the check detects a monitor that skips retirement"
      (ok (member :idle-retirement-not-observed
                  (%with-replaced 'cl-mcp/src/pool::%expire-idle-dedicated-workers
                                  (lambda (now) (declare (ignore now)))
                                  (lambda ()
                                    (concurrency-violation-kinds
                                     (run-concurrent-plan plan)))))))))

;;; ------------------------------------------------------------------------
;;; Controlled operation orderings

(deftest a-crash-is-counted-once-against-the-breaker
  ;; Gate the recovery's replacement spawn so the acquire arrives during recovery.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((worker (get-or-assign-worker "s0"))
          (base (%spawns-begun ledger))
          (gate (%gate-spawns ledger)))
      (%mark-dead ledger worker)
      (cl-mcp/src/pool::%check-worker-health)
      (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
      (let ((acquire (bt:make-thread (lambda () (get-or-assign-worker "s0"))
                                     :name "breaker-acquire")))
        (sleep 0.1)
        (ok (= 1 (length (%history "s0"))) "counted once while the recovery runs")
        (sb-thread:signal-semaphore gate 10)
        (let ((replacement (bt:join-thread acquire)))
          (ok (not (eq worker replacement)) "the acquire gets the replacement")
          (ok (= (1+ base) (%spawns-begun ledger)) "and no second one is spawned for it"))
        (ok (= 1 (length (%history "s0"))) "and still once afterwards")))))

(deftest a-recovery-counts-against-the-cap-from-the-start
  ;; The recovery spawned its replacement with no placeholder and no count,
  ;; so an acquire for the same session spawned a second one beside it, and
  ;; the pool briefly held more than its cap.
  (with-concurrent-pool (ledger :warmup 0 :max-size 2)
    (let ((worker (get-or-assign-worker "s0")))
      (get-or-assign-worker "s1")
      (let ((base (%spawns-begun ledger))
            (gate (%gate-spawns ledger)))
        (%mark-dead ledger worker)
        (cl-mcp/src/pool::%check-worker-health)
        (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
        (ok (= 2 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                   (cl-mcp/src/pool::%effective-pool-size)))
            "the replacement is counted while it spawns")
        (ok (handler-case (progn (get-or-assign-worker "s2") nil)
              (pool-capacity-exceeded () t))
            "so a third session is refused, not spawned for")
        (let ((same (bt:make-thread (lambda () (get-or-assign-worker "s0"))
                                    :name "cap-acquire")))
          (sleep 0.1)
          (ok (= (1+ base) (%spawns-begun ledger)) "the session's own acquire waits for it")
          (sb-thread:signal-semaphore gate 10)
          (ok (eq (bt:join-thread same)
                  (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                    (gethash "s0" cl-mcp/src/pool::*affinity-map*)))
              "and gets the replacement the recovery bound"))))))

(deftest a-surplus-standby-is-ended-outside-the-pool-lock
  ;; Replenishment ended a worker it could not register while holding
  ;; *POOL-LOCK* -- up to two seconds in which no session could be served.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((base (%spawns-begun ledger))
          (gate (%gate-spawns ledger)))
      (setf cl-mcp/src/pool:*worker-pool-warmup* 1)
      (cl-mcp/src/pool::%schedule-replenish)
      (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
      ;; The spawn in flight becomes a surplus: it was started for a pool
      ;; generation that is no longer the running one.  (Not by lowering the
      ;; cap: the replenishment thread has bound the value it started with.)
      (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
        (setf cl-mcp/src/pool::*generation* (cl-mcp/src/pool::%make-generation -1)))
      (let ((ending (sb-thread:make-semaphore))
            (waited nil))
        ;; End it slowly, and time how long the pool lock takes meanwhile.
        (setf cl-mcp/src/pool::*kill-worker-function*
              (let ((real cl-mcp/src/pool::*kill-worker-function*))
                (lambda (worker)
                  (sb-thread:signal-semaphore ending)
                  (sleep 0.5)
                  (funcall real worker))))
        (sb-thread:signal-semaphore gate 10)
        (ok (sb-thread:wait-on-semaphore ending :timeout 10) "the surplus is being ended")
        (let ((start (get-internal-real-time)))
          (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*) nil)
          (setf waited (/ (- (get-internal-real-time) start)
                          internal-time-units-per-second)))
        (ok (< waited 0.2) (format nil "the lock was free while it ended: ~,2Fs" waited))
        (%await (lambda ()
                  (let ((spawned (%ledger-value
                                  cl-mcp/specs/concurrency-fixtures::ledger-spawned ledger)))
                    (and spawned (ended-p ledger (first spawned))))))
        (ok (ended-p ledger (first (%ledger-value
                                    cl-mcp/specs/concurrency-fixtures::ledger-spawned
                                    ledger)))
            "and it was ended")))))

(deftest a-replenishment-does-not-feed-a-later-pool
  ;; A shutdown that gave up waiting for a replenishment's spawn, and a pool
  ;; initialized after it: the spawn completes into the new pool, which
  ;; must not take the old one's worker.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((base (%spawns-begun ledger))
          (gate (%gate-spawns ledger)))
      (setf cl-mcp/src/pool:*worker-pool-warmup* 1)
      (cl-mcp/src/pool::%schedule-replenish)
      (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
      ;; Give the shutdown one second to wait, then start the next pool.
      (setf cl-mcp/src/worker-client::*worker-startup-timeout* -14
            cl-mcp/src/pool:*worker-pool-warmup* 0)
      (shutdown-pool)
      (initialize-pool)
      (sb-thread:signal-semaphore gate 10)
      (%await (lambda ()
                (let ((spawned (%ledger-value
                                cl-mcp/specs/concurrency-fixtures::ledger-spawned ledger)))
                  (and spawned (ended-p ledger (first spawned))))))
      (let ((stale (first (%ledger-value
                           cl-mcp/specs/concurrency-fixtures::ledger-spawned ledger))))
        (ok (ended-p ledger stale) "the old pool's replenishment ended its worker")
        (ok (not (member stale (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                 (copy-list cl-mcp/src/pool::*all-workers*))))
            "and the new pool never took it")))))

(deftest a-shutdown-waits-for-a-recovery-no-longer-than-its-deadline
  ;; Hold the recovery's spawn past the shutdown deadline.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((worker (get-or-assign-worker "s0"))
          (base (%spawns-begun ledger))
          (gate (%gate-spawns ledger)))
      (%mark-dead ledger worker)
      (cl-mcp/src/pool::%check-worker-health)
      (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
      ;; A one-second deadline (startup timeout + 15).
      (setf cl-mcp/src/worker-client::*worker-startup-timeout* -14)
      (let ((start (get-internal-real-time)))
        (shutdown-pool)
        (let ((took (/ (- (get-internal-real-time) start)
                       internal-time-units-per-second)))
          (ok (< took 3) (format nil "it gave up at its deadline: ~,1Fs" took))))
      ;; The recovery ends its own worker once its spawn returns.
      (sb-thread:signal-semaphore gate 10)
      (ok (%await (lambda ()
                    (every (lambda (w) (ended-p ledger w))
                           (%ledger-value
                            cl-mcp/specs/concurrency-fixtures::ledger-spawned ledger))))
          "and the late replacement is ended by the recovery itself"))))

(deftest a-shutdown-waits-for-an-ending-its-snapshot-missed
  ;; A stand-in recovery thread holds shutdown before its worker snapshot while
  ;; RELEASE-SESSION takes its worker out. Gate that worker's exit to check that
  ;; shutdown also waits for workers missing from its snapshot.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let* ((worker (get-or-assign-worker "s0"))
           (window (sb-thread:make-semaphore))
           (end-gate (sb-thread:make-semaphore))
           (recovery (bt:make-thread
                      (lambda () (sb-thread:wait-on-semaphore window :timeout 30))
                      :name "stand-in-recovery"))
           (returned-at nil)
           (shutdown nil)
           (release nil))
      (unwind-protect
           (progn
             (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
               (push recovery cl-mcp/src/pool::*recovery-threads*))
             (setf shutdown (bt:make-thread
                             (lambda ()
                               (shutdown-pool)
                               (setf returned-at
                                     (cl-mcp/specs/concurrency-fixtures::%stamp)))
                             :name "shutdown"))
             ;; Past its wait for work in flight -- there is none -- and
             ;; waiting for the stand-in recovery thread.
             (%await (lambda () (not cl-mcp/src/pool::*pool-running*)))
             (sleep 0.2)
             (bt:with-lock-held ((cl-mcp/specs/concurrency-fixtures::ledger-lock ledger))
               (setf (gethash worker (cl-mcp/specs/concurrency-fixtures::ledger-end-gates
                                      ledger))
                     end-gate))
             (setf release (bt:make-thread (lambda () (cl-mcp/src/pool:release-session "s0"))
                                           :name "release"))
             (ok (%await (lambda ()
                           (member worker (%ledger-value
                                           cl-mcp/specs/concurrency-fixtures::ledger-ends-begun
                                           ledger))))
                 "the release is ending the worker")
             ;; Let the shutdown take its snapshot, which no longer lists it.
             (sb-thread:signal-semaphore window)
             (%await (lambda () returned-at) :within 1)
             (sb-thread:signal-semaphore end-gate)
             (bt:join-thread release)
             (bt:join-thread shutdown)
             (let ((ended-at (gethash worker (%ledger-value
                                              cl-mcp/specs/concurrency-fixtures::ledger-ended-at
                                              ledger))))
               (ok (and ended-at returned-at (<= ended-at returned-at))
                   "the shutdown returned only once the worker was ended")))
        (sb-thread:signal-semaphore window)
        (sb-thread:signal-semaphore end-gate)
        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (setf cl-mcp/src/pool::*recovery-threads*
                (remove recovery cl-mcp/src/pool::*recovery-threads*)))))))

(deftest a-root-sync-crash-leaves-a-worker-taken-elsewhere-alone
  ;; The root sync stands in for concurrent crash handling. It marks the
  ;; worker crashed and takes ownership of ending it before the acquire returns.
  (with-fake-pool (ledger :warmup 0)
    (let ((cl-mcp/src/project-root:*project-root* #p"/tmp/")
          (taken nil))
      (%with-replaced
       'cl-mcp/src/pool:send-root-to-session-worker
       (lambda (session-id path)
         (declare (ignore path))
         (let ((worker (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                         (gethash session-id cl-mcp/src/pool::*affinity-map*))))
           (setf taken worker
                 (worker-state worker) :crashed)
           (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
             (setf cl-mcp/src/pool::*all-workers*
                   (remove worker cl-mcp/src/pool::*all-workers*))
             (cl-mcp/src/pool::%begin-ending worker))))
       (lambda ()
         (ok (handler-case (progn (get-or-assign-worker "s0") nil)
               (error () t))
             "the acquire reports the crash")))
      (ok taken "the sync ran on the worker just lent")
      ;; What took it out ends it now.
      (cl-mcp/src/pool::%end-worker taken)
      (ok (= 1 (gethash taken (cl-mcp/specs/pool-fixtures:ledger-kill-count ledger) 0))
          (format nil "it was ended once, by what took it; ended ~D times"
                  (gethash taken (cl-mcp/specs/pool-fixtures:ledger-kill-count ledger) 0))))))

(deftest a-replenishment-decided-before-a-shutdown-is-waited-for
  ;; Hold the replenishment thread at startup, inside the pool lock, to verify
  ;; that shutdown waits for a replenishment already scheduled.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((starting (sb-thread:make-semaphore))
          (go (sb-thread:make-semaphore))
          (real cl-mcp/src/pool::*start-pool-thread-function*)
          (returned-at nil))
      (setf cl-mcp/src/pool::*start-pool-thread-function*
            (lambda (thunk name)
              (when (equal name "pool-replenish")
                (sb-thread:signal-semaphore starting)
                (sb-thread:wait-on-semaphore go :timeout 10))
              (funcall real thunk name)))
      (let ((scheduler (bt:make-thread
                        (lambda ()
                          (let ((cl-mcp/src/pool:*worker-pool-warmup* 1))
                            (cl-mcp/src/pool::%schedule-replenish)))
                        :name "replenish-scheduler")))
        (ok (sb-thread:wait-on-semaphore starting :timeout 10)
            "the replenishment is decided and about to start")
        (let ((shutdown (bt:make-thread
                         (lambda () (shutdown-pool)
                           (setf returned-at
                                 (cl-mcp/specs/concurrency-fixtures::%stamp)))
                         :name "replenish-shutdown")))
          (sleep 0.1)
          (ok (null returned-at) "the shutdown cannot pass the decision")
          (sb-thread:signal-semaphore go)
          (bt:join-thread scheduler)
          (bt:join-thread shutdown)
          (ok (null (cl-mcp/specs/concurrency-fixtures::after-shutdown-violations
                     ledger returned-at))
              "and once it returns, the replenishment has come and gone"))))))

(deftest a-pool-left-owing-work-does-not-weigh-on-the-next
  ;; A pending spawn or replenishment from a shut-down pool cannot consume the
  ;; next pool's capacity. With a cap of one, a leaked count fills the new pool.
  (with-concurrent-pool (ledger :warmup 0 :max-size 1)
    (let ((gate (%gate-spawns ledger))
          (base (%spawns-begun ledger)))
      (let ((stuck (bt:make-thread (lambda ()
                                     (ignore-errors (get-or-assign-worker "s0")))
                                   :name "stuck-acquire")))
        (setf cl-mcp/src/pool:*worker-pool-warmup* 1)
        (cl-mcp/src/pool::%schedule-replenish)
        (%await (lambda () (>= (%spawns-begun ledger) (1+ base))))
        (setf cl-mcp/src/worker-client::*worker-startup-timeout* -14)
        (shutdown-pool)
        ;; New spawns are not gated; the old ones still wait on the gate
        ;; they took.
        (bt:with-lock-held ((cl-mcp/specs/concurrency-fixtures::ledger-lock ledger))
          (setf (cl-mcp/specs/concurrency-fixtures::ledger-spawn-gate ledger) nil))
        (setf cl-mcp/src/pool:*worker-pool-warmup* 0)
        (initialize-pool)
        (ok (typep (get-or-assign-worker "s1") 'cl-mcp/src/worker-client:worker)
            "the new pool lends its one worker, the old spawn notwithstanding")
        (sb-thread:signal-semaphore gate 10)
        (bt:join-thread stuck)
        (ok (%await (lambda ()
                      (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                        (zerop (cl-mcp/src/pool::generation-spawns
                                cl-mcp/src/pool::*generation*)))))
            "and the new pool's account never held the old spawn")))))

(deftest late-work-stays-with-its-generation
  ;; What a shutdown that gave up on its deadline leaves behind is the
  ;; stopped generation's: a new pool of one worker neither refuses for it
  ;; nor takes its worker in.
  (dolist (kind +late-kinds+)
    (dolist (warmup '(0 1))
      (let ((violations (run-late-scenario
                         (list :late kind :max-size 1 :warmup warmup))))
        (ok (null violations)
            (format nil "~(~A~), warmup ~D~@[: ~S~]" kind warmup violations)))))
  (testing "and the check catches one account carried across pools"
    (ok (intersection '(:new-pool-refused :late-worker-joined-new-pool
                        :new-account-holds-old-work)
                      (concurrency-violation-kinds
                       (%with-replaced 'cl-mcp/src/pool::%make-generation
                                       (lambda (id)
                                         (declare (ignore id))
                                         cl-mcp/src/pool::*generation*)
                                       (lambda ()
                                         (run-late-scenario
                                          (list :late :acquire-spawn :max-size 1
                                                :warmup 0)))))))))

(deftest an-initialize-waits-for-the-shutdown-it-follows
  ;; Hold shutdown on an in-flight spawn while initialization tries to
  ;; acquire the lifecycle lock.
  (with-concurrent-pool (ledger :warmup 0 :max-size 4)
    (let ((base (%spawns-begun ledger))
          (gate (%gate-spawns ledger))
          (acquire (bt:make-thread (lambda () (ignore-errors (get-or-assign-worker "s0")))
                                   :name "lifecycle-acquire"))
          (shut-down nil)
          (initialized nil))
      (%await (lambda () (> (%spawns-begun ledger) base)))
      (let ((shutdown (bt:make-thread (lambda () (shutdown-pool) (setf shut-down t))
                                      :name "lifecycle-shutdown")))
        (%await (lambda () (not cl-mcp/src/pool::*pool-running*)))
        (let ((initialize (bt:make-thread (lambda () (initialize-pool) (setf initialized t))
                                          :name "lifecycle-initialize")))
          (sleep 0.3)
          (ok (and (not shut-down) (not initialized))
              "the initialize waits while the shutdown is under way")
          (ok (not cl-mcp/src/pool::*pool-running*) "no pool is started meanwhile")
          ;; New spawns are not gated; the held one returns.
          (bt:with-lock-held ((cl-mcp/specs/concurrency-fixtures::ledger-lock ledger))
            (setf (cl-mcp/specs/concurrency-fixtures::ledger-spawn-gate ledger) nil))
          (sb-thread:signal-semaphore gate 10)
          (bt:join-thread shutdown)
          (bt:join-thread initialize)
          (bt:join-thread acquire)
          (ok (and shut-down initialized) "both finish, the shutdown first")
          (ok cl-mcp/src/pool::*pool-running* "the new pool is running")
          (let ((health cl-mcp/src/pool::*health-thread*))
            (ok (and health (bt:thread-alive-p health))
                "with its health monitor, which the shutdown did not join"))
          (let ((worker (get-or-assign-worker "n1")))
            (ok (member worker (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                 (copy-list cl-mcp/src/pool::*all-workers*)))
                "and it lends and keeps its workers")))))))

;;; ------------------------------------------------------------------------
;;; Waiting for a worker

(defun %request-thread (id params)
  "Make request ID of session \"owner\" with PARAMS on a thread of its own."
  (bt:make-thread (lambda ()
                    (let ((*current-session-id* "owner"))
                      (proxy-to-worker id "worker/q" params)))
                  :name (format nil "wait-request-~A" id)))

(deftest a-cancelled-request-stops-waiting-at-once
  (with-fake-worker (server worker)
    (hold server "worker/r")
    (let ((r (start-request "owner" 7 "worker/r")))
      (await-received server "worker/r")
      (let ((q (%request-thread 8 (make-ht "timeout_seconds" 60))))
        (await-phase "owner" 8 :waiting-to-send)
        (sleep 0.1)
        (let ((start (get-internal-real-time)))
          (cancel-request 8 "owner")
          (let ((result (bt:join-thread q))
                (took (/ (- (get-internal-real-time) start)
                         internal-time-units-per-second)))
            (ok (< took 1) (format nil "it returned at once: ~,2Fs" took))
            (ok (equal "not-executed" (execution-status result)))
            (ok (search "cancelled before it was sent" (result-text result)))
            (ok (not (received-p server "worker/q")) "it was never sent")
            (ok (not (fake-server-dropped-p server)) "and the worker was kept")))
        (release server "worker/r")
        (ok (not (gethash "isError" (request-result r)))
            "the request it waited behind still gets its answer")))))

(deftest a-request-waits-no-longer-than-its-deadline
  (let ((saved cl-mcp/src/proxy::*proxy-rpc-buffer*))
    (setf cl-mcp/src/proxy::*proxy-rpc-buffer* 0)
    (unwind-protect
         (with-fake-worker (server worker)
           (hold server "worker/r")
           (let ((r (start-request "owner" 7 "worker/r")))
             (await-received server "worker/r")
             (let* ((start (get-internal-real-time))
                    (result (bt:join-thread
                             (%request-thread 8 (make-ht "timeout_seconds" 1))))
                    (took (/ (- (get-internal-real-time) start)
                             internal-time-units-per-second)))
               (ok (< 0.8 took 3) (format nil "it gave up after its deadline: ~,2Fs" took))
               (ok (equal "not-executed" (execution-status result)))
               (ok (search "still running another request" (result-text result)))
               (ok (not (received-p server "worker/q")))
               (ok (eq :bound (worker-state worker)) "the worker is left alone"))
             (release server "worker/r")
             (ok (not (gethash "isError" (request-result r))))))
      (setf cl-mcp/src/proxy::*proxy-rpc-buffer* saved))))

(deftest a-queue-timeout-cuts-short-even-the-first-poll
  (with-fake-worker (server worker)
    (hold server "worker/r")
    (let ((running (start-request "owner" 7 "worker/r")))
      (unwind-protect
           (let ((*current-session-id* "owner")
                 (cl-mcp/src/proxy::*proxy-rpc-buffer* 0)
                 ;; A whole polling slice would greatly exceed this queue budget.
                 (cl-mcp/src/worker-client::*stream-wait-slice* 1))
             (ok (await-received server "worker/r"))
             (let* ((start (get-internal-real-time))
                    (answer (proxy-to-worker 8 "worker/eval"
                                             (make-ht "timeout_seconds" 1
                                                      "queue_timeout_seconds" 0.04d0)))
                    (took (/ (- (get-internal-real-time) start)
                             internal-time-units-per-second)))
               (ok (< took 0.8) "the queue wait gets neither a whole slice nor the RPC margin")
               (ok (gethash "isError" answer))
               (ok (equal "not-executed" (execution-status answer)))
               (ok (search "queue" (result-text answer) :test #'char-equal))
               (ok (gethash "queue_timed_out" answer))
               (ok (typep (gethash "queue_wait_ms" answer) '(integer 39 *)))
               (ok (not (nth-value 1 (gethash "evaluation_ms" answer))))
               (ok (not (received-p server "worker/eval")))
               (ok (eq :bound (worker-state worker)))))
        (release server "worker/r")
        (ok (not (gethash "isError" (request-result running))))))))

(deftest a-waiting-request-keeps-its-place-between-polls
  ;; Suspend the first waiter inside its cancellation check. Once the stream
  ;; is free, a later caller must still wait for that waiter to take its turn.
  (with-fake-worker (server worker)
    (let ((checking (sb-thread:make-semaphore))
          (resume (sb-thread:make-semaphore))
          (observed (sb-thread:make-semaphore))
          (first nil) (second nil) (order nil))
      (flet ((run (id while-waiting)
               (bt:make-thread
                (lambda ()
                  (cl-mcp/src/worker-client::%call-with-stream-held
                   worker (lambda ()
                            (push id order)
                            (when (= id 2) (sb-thread:signal-semaphore observed)))
                   :timeout 10 :while-waiting while-waiting)))))
        (unwind-protect
             (progn
               (bt:with-lock-held ((cl-mcp/src/worker-client::worker-stream-lock worker))
                 (setf first (run 1 (lambda ()
                                      (sb-thread:signal-semaphore checking)
                                      (sb-thread:wait-on-semaphore resume :timeout 5)
                                      :wait)))
                 (ok (sb-thread:wait-on-semaphore checking :timeout 5)))
               (setf second (run 2 (lambda ()
                                     (sb-thread:signal-semaphore observed)
                                     :wait)))
               (ok (sb-thread:wait-on-semaphore observed :timeout 5)))
          (sb-thread:signal-semaphore resume)
          (when first (bt:join-thread first))
          (when second (bt:join-thread second)))
        (ok (equal '(1 2) (reverse order)))))))

;;; ------------------------------------------------------------------------
;;; A full pool

(deftest a-full-pool-refuses-at-once
  ;; The policy: no queue.  An acquire that finds no room is refused
  ;; immediately, and the request it was for reports that it did not run.
  (with-fake-pool (ledger :warmup 0 :max-size 1)
    (declare (ignorable ledger))
    (get-or-assign-worker "s0")
    (let ((start (get-internal-real-time)))
      (ok (handler-case (progn (get-or-assign-worker "s1") nil)
            (pool-capacity-exceeded () t)))
      (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 0.2)
          "at once"))
    (let ((result (let ((*current-session-id* "s1"))
                    (proxy-to-worker 1 "worker/eval" (make-ht)))))
      (ok (gethash "isError" result))
      (ok (search "Pool size limit reached" (result-text result)))
      (ok (equal "not-executed" (execution-status result))))
    (run-pending-work ledger)))
