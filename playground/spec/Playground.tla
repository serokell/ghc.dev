----------------------------- MODULE Playground -----------------------------
(***************************************************************************)
(* How the page shares one GHC: the check loop                             *)
(* (frontend/src/lib/checker.svelte.ts), Run                               *)
(* (frontend/src/lib/runner.svelte.ts) and the notebook's replays          *)
(* (frontend/src/lib/Notebook.svelte) send requests to the compiler        *)
(* (frontend/src/lib/worker-client.svelte.ts), which queues them for the   *)
(* worker (frontend/src/wasm/worker.ts), which has GHC                     *)
(* (driver/Playground.hs) answer them one at a time. The visitor edits,    *)
(* runs, interrupts, stops GHC and switches compilers at any moment in     *)
(* between.                                                                *)
(*                                                                         *)
(* A step is a macrotask: an event of the visitor's, a message, a timer.   *)
(* Promise continuations and Svelte's effects are microtasks, which run    *)
(* before the next macrotask: the macrotasks here wait while one is due    *)
(* (Quiet).                                                                *)
(*                                                                         *)
(* The text of the modules is a version, 0..MaxEdits, and `good' is the    *)
(* versions that compile. A run's key, and what a cell or a run was        *)
(* evaluated against, is <<compiler, version>>.                            *)
(***************************************************************************)
EXTENDS Integers, Sequences

CONSTANTS MaxEdits, MaxRestarts, MaxRuns, MaxInterrupts, Cells

Versions == 0..MaxEdits
NoVer == -1
Other(c) == IF c = "A" THEN "B" ELSE "A"
NoReq == [id |-> 0, type |-> "none", ver |-> NoVer, cell |-> 0, tok |-> 0]
NoKey == <<"none", NoVer>>
NoReplay == [has |-> FALSE, tok |-> 0, todo |-> <<>>]
NoResult == [has |-> FALSE, ok |-> FALSE]

VARIABLES
  \* The editor: the modules' version, which versions compile, edits (every
  \* scheduled check counts as one), the compiler picked.
  ver, good, edits, cid,
  \* Checker: the debounce timer; "idle", "syncing" (file names) or
  \* "loading"; another check owed; the edit it checks; the result shown,
  \* the version it is of, and whether it is a stopped load's.
  timer, phase, again, editedAt, checking, result, checkedVer, stopped,
  \* Runner: "idle", "waiting" (for the check) or "running"; runs asked
  \* for; the key and the request of the run; the last run's output, by key.
  rstate, runs, rkey, runReq, lastRun,
  \* Notebook: shown yet; the session it last replayed; the replay's token
  \* and the cells still to evaluate; the request evaluating, whether an
  \* edit interrupted it; the cells (and the evaluation that last ended in
  \* each); whether it takes no input; the evaluations whose Interrupt the
  \* visitor clicked (a history variable).
  nbMounted, nbSeen, nbSeenEdits, nbToken, replay, nbEval, ibe, cells, nbBusy, nbIntd,
  \* The compiler: queued requests, the one GHC works on, restarts, whether
  \* the worker is up, the last good load (restored after a stop), GHC's
  \* session (bumped as modules are loaded into a fresh GHCi), aborted
  \* requests, requests that end without an answer, and the visitor's
  \* interrupts so far (bounded).
  cq, cactive, gen, cbooted, lastLoad, reloadVer, session, nextId, aborted, ends, ints,
  \* The worker and GHC: messages each way, the request evaluating (which
  \* an interrupt can stop), whether it was interrupted, the version GHC has
  \* loaded, and its compiler.
  toW, wq, wactive, evaluating, wint, toC, ghcLoaded, wcid

editor == <<ver, good, edits, cid>>
checker == <<timer, phase, again, editedAt, checking, result, checkedVer, stopped>>
runner == <<rstate, runs, rkey, runReq, lastRun>>
nb == <<nbMounted, nbSeen, nbSeenEdits, nbToken, replay, nbEval, ibe, cells, nbBusy, nbIntd>>
compiler == <<cq, cactive, gen, cbooted, lastLoad, reloadVer, session, nextId, aborted, ends, ints>>
worker == <<toW, wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>
vars == <<editor, checker, runner, nb, compiler, worker>>

Runnable == result.has /\ result.ok
RunKey == <<cid, checkedVer>>
Req(t, v, c, k) == [id |-> nextId, type |-> t, ver |-> v, cell |-> c, tok |-> k]
Queued(id) == \E i \in 1..Len(cq) : cq[i].id = id
Without(s, id) == SelectSeq(s, LAMBDA r : r.id # id)
SeqOf(S) == LET f[i \in 0..Cells] == IF i = 0 THEN <<>> ELSE IF i \in S THEN Append(f[i-1], i) ELSE f[i-1]
            IN f[Cells]

-----------------------------------------------------------------------------
(* Compiler.abort: a queued request is dropped, and ends unanswered; the   *)
(* one GHC works on is interrupted, if a run or a GHCi line, and answers.  *)
AbortEnds(id) ==
  IF id \notin aborted /\ Queued(id)
  THEN Append(ends, [req |-> CHOOSE r \in {cq[i] : i \in 1..Len(cq)} : r.id = id, why |-> "aborted"])
  ELSE ends
AbortToW(id) ==
  IF id \notin aborted /\ ~Queued(id) /\ cactive.id = id
  THEN Append(toW, [kind |-> "int", req |-> NoReq, target |-> id])
  ELSE toW
Abort(id) ==
  /\ aborted' = aborted \cup {id}
  /\ cq' = Without(cq, id) /\ ends' = AbortEnds(id) /\ toW' = AbortToW(id)

-----------------------------------------------------------------------------
\* Microtasks

\* The next request starts once GHC is up and the one before it answered.
ClientStart ==
  /\ cactive = NoReq /\ cq # <<>> /\ cbooted
  /\ cactive' = Head(cq) /\ cq' = Tail(cq)
  /\ toW' = Append(toW, [kind |-> "req", req |-> Head(cq), target |-> 0])
  /\ UNCHANGED <<editor, checker, runner, nb, gen, cbooted, lastLoad, reloadVer, session, nextId,
                 aborted, ends, ints, wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>

\* The notebook appears with the first successful load.
NbMount ==
  /\ ~nbMounted /\ Runnable
  /\ nbMounted' = TRUE /\ nbSeenEdits' = edits
  /\ UNCHANGED <<editor, checker, runner, nbSeen, nbToken, replay, nbEval, ibe, cells, nbBusy, nbIntd, compiler, worker>>

\* An edit interrupts the cell evaluating: it is evaluated again with the
\* edit's load.
NbOnEdit ==
  /\ nbMounted /\ nbSeenEdits # edits
  /\ nbSeenEdits' = edits
  /\ IF nbEval # 0 /\ ~ibe
     THEN ibe' = TRUE /\ Abort(nbEval)
     ELSE UNCHANGED <<ibe, aborted, cq, ends, toW>>
  /\ UNCHANGED <<editor, checker, runner, nbMounted, nbSeen, nbToken, replay, nbEval, cells, nbBusy, nbIntd,
                 cactive, gen, cbooted, lastLoad, reloadVer, session, nextId, ints,
                 wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>

\* A new session: the evaluation of the replay before is aborted, and its
\* answer ignored; the cells not stopped go stale and are evaluated again.
NbReplay ==
  /\ nbMounted /\ nbSeen # session
  /\ nbSeen' = session /\ nbToken' = nbToken + 1
  /\ aborted' = IF nbEval # 0 THEN aborted \cup {nbEval} ELSE aborted
  /\ ends' = IF nbEval # 0 THEN AbortEnds(nbEval) ELSE ends
  /\ toW' = IF nbEval # 0 THEN AbortToW(nbEval) ELSE toW
  /\ cells' = [i \in 1..Cells |-> IF cells[i].stopped THEN cells[i] ELSE [cells[i] EXCEPT !.stale = TRUE]]
  /\ ibe' = FALSE
  /\ LET todo == SeqOf({i \in 1..Cells : ~cells[i].stopped}) IN
     IF todo = <<>>
     THEN /\ replay' = NoReplay /\ nbEval' = 0 /\ nbBusy' = FALSE
          /\ cq' = Without(cq, nbEval) /\ UNCHANGED nextId
     ELSE /\ nbBusy' = TRUE
          /\ replay' = [has |-> TRUE, tok |-> nbToken + 1, todo |-> Tail(todo)]
          /\ cq' = Append(Without(cq, nbEval), Req("ghci", NoVer, Head(todo), nbToken + 1))
          /\ nextId' = nextId + 1 /\ nbEval' = nextId
  /\ UNCHANGED <<editor, checker, runner, nbMounted, nbSeenEdits, nbIntd, cactive, gen, cbooted, lastLoad,
                 reloadVer, session, ints, wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>

\* Runner, once the check it waited for is done: the modules as checked
\* run, if they compiled.
RunCont ==
  /\ rstate = "waiting" /\ ~checking
  /\ IF Runnable
     THEN /\ rstate' = "running" /\ rkey' = RunKey
          /\ cq' = Append(cq, Req("run", NoVer, 0, 0)) /\ nextId' = nextId + 1 /\ runReq' = nextId
     ELSE rstate' = "idle" /\ UNCHANGED <<rkey, cq, nextId, runReq>>
  /\ UNCHANGED <<editor, checker, runs, lastRun, nb, cactive, gen, cbooted, lastLoad, reloadVer, session,
                 aborted, ends, ints, worker>>

-----------------------------------------------------------------------------
(* What the page does with a load's result, a run's, a cell's.             *)

\* Checker: the result is shown, whatever comes next: it is what GHC has.
\* A stopped load's is the load GHC was restored to, if any. A load that a
\* switch of compilers ended has none.
CheckDone(res) ==
  /\ IF res.set
     THEN result' = [has |-> TRUE, ok |-> res.ok] /\ checkedVer' = res.ver /\ stopped' = res.stopped
     ELSE UNCHANGED <<result, checkedVer, stopped>>
  /\ IF again
     THEN phase' = "syncing" /\ editedAt' = edits /\ again' = FALSE /\ UNCHANGED checking
     ELSE phase' = "idle" /\ checking' = (edits # editedAt) /\ UNCHANGED <<again, editedAt>>
  /\ UNCHANGED timer

\* Runner: `ran' is what GHC ran, or NoKey if the run never ran (aborted
\* while queued, or GHC restarted): then it leaves no output.
RunDone(ran) ==
  /\ lastRun' = IF ran = NoKey THEN lastRun ELSE [has |-> TRUE, key |-> rkey, ran |-> ran]
  /\ rstate' = "idle"
  /\ UNCHANGED <<runs, rkey, runReq>>

\* Notebook.evaluate's end. An evaluation of an old replay is ignored (each
\* replay evaluates one cell at a time, so the token tells it apart). One
\* that an edit interrupted, or that a restart ended, is stale and ends the
\* replay: the next session's replay evaluates it again. One that the
\* visitor interrupted is stopped, and the replay goes on.
CellDone(req, answered, ran, intr) ==
  IF req.tok # nbToken
  THEN UNCHANGED <<nb, cq, nextId>>
  ELSE
  /\ LET visitor == req.id \in aborted /\ ~ibe IN
     /\ cells' = [cells EXCEPT ![req.cell] =
                   IF answered THEN [out |-> TRUE, ran |-> ran, stopped |-> visitor /\ intr, stale |-> ibe, by |-> req.id]
                   ELSE IF visitor THEN [@ EXCEPT !.stopped = TRUE, !.by = req.id]
                   ELSE [@ EXCEPT !.stale = TRUE, !.by = req.id]]
     /\ IF ibe \/ (~answered /\ ~visitor) \/ replay.todo = <<>>
        THEN replay' = NoReplay /\ nbBusy' = FALSE /\ nbEval' = 0 /\ UNCHANGED <<cq, nextId>>
        ELSE /\ replay' = [replay EXCEPT !.todo = Tail(replay.todo)]
             /\ cq' = Append(cq, Req("ghci", NoVer, Head(replay.todo), nbToken)) /\ nextId' = nextId + 1
             /\ nbEval' = nextId
             /\ UNCHANGED nbBusy
  /\ ibe' = FALSE
  /\ UNCHANGED <<nbMounted, nbSeen, nbSeenEdits, nbToken, nbIntd>>

\* A request that ends unanswered: aborted while queued, or ended by a
\* restart. A stopped load's result is the load GHC is restored to, if any.
Ended ==
  /\ ends # <<>>
  /\ ends' = Tail(ends)
  /\ LET e == Head(ends) IN
     CASE e.req.type = "load" ->
            /\ CheckDone([set |-> e.why = "stop", ok |-> lastLoad # NoVer, ver |-> lastLoad,
                           stopped |-> lastLoad # NoVer])
            /\ UNCHANGED <<runner, nb, cq, nextId>>
       [] e.req.type = "run" ->
            RunDone(NoKey) /\ UNCHANGED <<checker, nb, cq, nextId>>
       [] e.req.type = "ghci" ->
            CellDone(e.req, FALSE, NoKey, FALSE) /\ UNCHANGED <<checker, runner>>
  /\ UNCHANGED <<editor, cactive, gen, cbooted, lastLoad, reloadVer, session, aborted, ints, worker>>

Micro == ClientStart \/ NbMount \/ NbOnEdit \/ NbReplay \/ RunCont \/ Ended
Quiet == ~ENABLED Micro

-----------------------------------------------------------------------------
\* Macrotasks: the system

TimerFires ==
  /\ Quiet /\ timer
  /\ timer' = FALSE
  /\ IF phase # "idle" THEN again' = TRUE /\ UNCHANGED <<phase, editedAt>>
     ELSE phase' = "syncing" /\ editedAt' = edits /\ UNCHANGED again
  /\ UNCHANGED <<editor, checking, result, checkedVer, stopped, runner, nb, compiler, worker>>

\* The file names are in step with the headers: the modules are sent as
\* they are now.
SyncDone ==
  /\ Quiet /\ phase = "syncing"
  /\ phase' = "loading"
  /\ cq' = Append(cq, Req("load", ver, 0, 0)) /\ nextId' = nextId + 1
  /\ UNCHANGED <<editor, timer, again, editedAt, checking, result, checkedVer, stopped, runner, nb,
                 cactive, gen, cbooted, lastLoad, reloadVer, session, aborted, ends, ints, worker>>

\* The worker takes a message. A request waits its turn; an interrupt
\* interrupts its target if GHC is evaluating it. (The compiler sends the
\* next request only once this one is answered, so the target can only be
\* the request evaluating, or one that has ended: checking it is defence in
\* depth, which the invariants can't tell from no check.)
WorkerRecv ==
  /\ Quiet /\ toW # <<>>
  /\ toW' = Tail(toW)
  /\ LET m == Head(toW) IN
     IF m.kind = "req" THEN wq' = Append(wq, m.req) /\ UNCHANGED wint
     ELSE IF evaluating = m.target /\ m.target # 0 THEN wint' = TRUE /\ UNCHANGED wq
     ELSE UNCHANGED <<wq, wint>>
  /\ UNCHANGED <<editor, checker, runner, nb, compiler, wactive, evaluating, toC, ghcLoaded, wcid>>

WorkerStart ==
  /\ Quiet /\ wactive = NoReq /\ wq # <<>>
  /\ wactive' = Head(wq) /\ wq' = Tail(wq)
  /\ evaluating' = IF Head(wq).type \in {"run", "ghci"} THEN Head(wq).id ELSE 0
  /\ UNCHANGED <<editor, checker, runner, nb, compiler, toW, wint, toC, ghcLoaded, wcid>>

\* A load that fails leaves GHC with the last good one's modules, for runs
\* and GHCi.
WorkerFinish ==
  /\ Quiet /\ wactive # NoReq
  /\ LET ok == wactive.type = "load" => wactive.ver \in good IN
     /\ toC' = Append(toC, [req |-> wactive, ok |-> ok, ran |-> <<wcid, ghcLoaded>>, intr |-> wint])
     /\ ghcLoaded' = IF wactive.type = "load" /\ ok THEN wactive.ver ELSE ghcLoaded
  /\ wactive' = NoReq /\ evaluating' = 0 /\ wint' = FALSE
  /\ UNCHANGED <<editor, checker, runner, nb, compiler, toW, wq, wcid>>

\* The compiler takes GHC's answer: a good load is GHC's new session.
Deliver ==
  /\ Quiet /\ toC # <<>>
  /\ toC' = Tail(toC)
  /\ cactive' = NoReq
  /\ LET r == Head(toC) IN
     CASE r.req.type = "load" ->
            /\ lastLoad' = IF r.ok THEN r.req.ver ELSE lastLoad
            /\ session' = IF r.ok THEN session + 1 ELSE session
            /\ CheckDone([set |-> TRUE, ok |-> r.ok, ver |-> r.req.ver, stopped |-> FALSE])
            /\ UNCHANGED <<runner, nb, cq, nextId>>
       [] r.req.type = "run" ->
            RunDone(r.ran) /\ UNCHANGED <<lastLoad, session, checker, nb, cq, nextId>>
       [] r.req.type = "ghci" ->
            CellDone(r.req, TRUE, r.ran, r.intr) /\ UNCHANGED <<lastLoad, session, checker, runner>>
  /\ UNCHANGED <<editor, gen, cbooted, reloadVer, aborted, ends, ints,
                 toW, wq, wactive, evaluating, wint, ghcLoaded, wcid>>

\* A new worker is up. After a stop, the last good load is loaded again,
\* before any request: a new session.
Boot ==
  /\ Quiet /\ ~cbooted
  /\ cbooted' = TRUE /\ ghcLoaded' = reloadVer /\ reloadVer' = NoVer
  /\ session' = IF reloadVer # NoVer THEN session + 1 ELSE session
  /\ UNCHANGED <<editor, checker, runner, nb, cq, cactive, gen, lastLoad, nextId, aborted, ends, ints,
                 toW, wq, wactive, evaluating, wint, toC, wcid>>

-----------------------------------------------------------------------------
\* Macrotasks: the visitor

\* A new worker. The request in progress ends unanswered; on a switch, so
\* do those queued, which were for the other compiler.
Respawn(why, newCid) ==
  /\ gen' = gen + 1 /\ cbooted' = FALSE /\ wcid' = newCid
  /\ toW' = <<>> /\ toC' = <<>> /\ wq' = <<>> /\ wactive' = NoReq /\ evaluating' = 0 /\ wint' = FALSE
  /\ ghcLoaded' = NoVer
  /\ LET active == IF cactive # NoReq THEN <<cactive>> ELSE <<>>
         ended == IF why = "switch" THEN active \o cq ELSE active IN
     /\ ends' = ends \o [i \in 1..Len(ended) |-> [req |-> ended[i], why |-> why]]
     /\ cq' = IF why = "switch" THEN <<>> ELSE cq
  /\ cactive' = NoReq

ScheduleCheck == edits' = edits + 1 /\ checking' = TRUE /\ timer' = TRUE

Edit ==
  /\ Quiet /\ ver < MaxEdits
  /\ ver' = ver + 1 /\ ScheduleCheck
  /\ UNCHANGED <<good, cid, phase, again, editedAt, result, checkedVer, stopped, runner, nb, compiler, worker>>

\* Stop, while GHC loads: the load ends, and GHC restarts with the last
\* good load.
Stop ==
  /\ Quiet /\ cactive.type = "load" /\ gen < MaxRestarts
  /\ Respawn("stop", cid) /\ reloadVer' = lastLoad
  /\ UNCHANGED <<editor, checker, runner, nb, lastLoad, session, nextId, aborted, ints>>

\* Another compiler: it starts with nothing loaded, so nothing is shown
\* as compiled until it has checked the modules.
Switch ==
  /\ Quiet /\ gen < MaxRestarts
  /\ cid' = Other(cid)
  /\ Respawn("switch", Other(cid)) /\ lastLoad' = NoVer /\ reloadVer' = NoVer
  /\ result' = NoResult /\ checkedVer' = NoVer /\ stopped' = FALSE
  /\ ScheduleCheck
  /\ UNCHANGED <<ver, good, phase, again, editedAt, runner, nb, session, nextId, aborted, ints>>

\* Run, during a check, waits for it.
RunClick ==
  /\ Quiet /\ rstate = "idle" /\ Runnable /\ runs < MaxRuns
  /\ runs' = runs + 1
  /\ IF checking
     THEN rstate' = "waiting" /\ UNCHANGED <<rkey, runReq, cq, nextId>>
     ELSE /\ rstate' = "running" /\ rkey' = RunKey
          /\ cq' = Append(cq, Req("run", NoVer, 0, 0)) /\ nextId' = nextId + 1 /\ runReq' = nextId
  /\ UNCHANGED <<editor, checker, lastRun, nb, cactive, gen, cbooted, lastLoad, reloadVer, session,
                 aborted, ends, ints, worker>>

\* Cancel, while it waits; Interrupt, while it runs.
RunInterrupt ==
  /\ Quiet /\ rstate # "idle" /\ ints < MaxInterrupts
  /\ ints' = ints + 1
  /\ IF rstate = "waiting"
     THEN rstate' = "idle" /\ UNCHANGED <<aborted, cq, ends, toW>>
     ELSE Abort(runReq) /\ UNCHANGED rstate
  /\ UNCHANGED <<editor, checker, runs, rkey, runReq, lastRun, nb, cactive, gen, cbooted, lastLoad,
                 reloadVer, session, nextId, wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>

\* A slow cell's Interrupt.
NbInterrupt ==
  /\ Quiet /\ nbEval # 0 /\ ints < MaxInterrupts
  /\ ints' = ints + 1
  /\ Abort(nbEval)
  /\ nbIntd' = nbIntd \cup {nbEval}
  /\ UNCHANGED <<editor, checker, runner, nbMounted, nbSeen, nbSeenEdits, nbToken, replay, nbEval, ibe,
                 cells, nbBusy, cactive, gen, cbooted, lastLoad, reloadVer, session, nextId,
                 wq, wactive, evaluating, wint, toC, ghcLoaded, wcid>>

-----------------------------------------------------------------------------

Init ==
  /\ ver = 0 /\ good \in SUBSET Versions /\ edits = 0 /\ cid = "A"
  \* The page checks the modules as it opens.
  /\ timer = FALSE /\ phase = "syncing" /\ again = FALSE /\ editedAt = 0 /\ checking = TRUE
  /\ result = NoResult /\ checkedVer = NoVer /\ stopped = FALSE
  /\ rstate = "idle" /\ runs = 0 /\ rkey = NoKey /\ runReq = 0
  /\ lastRun = [has |-> FALSE, key |-> NoKey, ran |-> NoKey]
  /\ nbMounted = FALSE /\ nbSeen = -1 /\ nbSeenEdits = 0 /\ nbToken = 0
  /\ replay = NoReplay /\ nbEval = 0 /\ ibe = FALSE /\ nbBusy = FALSE /\ nbIntd = {}
  /\ cells = [i \in 1..Cells |-> [out |-> FALSE, ran |-> NoKey, stopped |-> FALSE, stale |-> FALSE, by |-> 0]]
  /\ cq = <<>> /\ cactive = NoReq /\ gen = 0 /\ cbooted = FALSE
  /\ lastLoad = NoVer /\ reloadVer = NoVer /\ session = 0 /\ nextId = 1
  /\ aborted = {} /\ ends = <<>> /\ ints = 0
  /\ toW = <<>> /\ wq = <<>> /\ wactive = NoReq /\ evaluating = 0 /\ wint = FALSE /\ toC = <<>>
  /\ ghcLoaded = NoVer /\ wcid = "A"

System == TimerFires \/ SyncDone \/ WorkerRecv \/ WorkerStart \/ WorkerFinish \/ Deliver \/ Boot
Visitor == Edit \/ Stop \/ Switch \/ RunClick \/ RunInterrupt \/ NbInterrupt
Next == Micro \/ System \/ Visitor

\* The system makes progress; the visitor needn't do anything.
Fairness == WF_vars(Micro) /\ WF_vars(System)

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
\* Safety

\* GHC is only interrupted in a run or a GHCi line that was aborted.
InterruptsHitTheirTarget == wint => evaluating \in aborted

\* The output shown for the program as it is (its key) is of a run of it.
RunShownIsOfTheKey ==
  (Quiet /\ Runnable /\ lastRun.has /\ lastRun.key = RunKey) => lastRun.ran = lastRun.key

\* A cell's output, unless dimmed (stale) or stopped, is of the modules
\* that the page shows as compiled.
CellsShownAreOfTheModules ==
  (Quiet /\ Runnable /\ nbMounted) =>
    \A i \in 1..Cells : (cells[i].out /\ ~cells[i].stale /\ ~cells[i].stopped) => cells[i].ran = RunKey

\* A cell is stopped only if the visitor interrupted it: the page doesn't
\* stop cells on its own, as they would then not be evaluated again.
StoppedByTheVisitor == \A i \in 1..Cells : cells[i].stopped => cells[i].by \in nbIntd

\* Once no load is under way, GHC has the modules that the page shows as
\* compiled.
NoLoad(s) == \A i \in 1..Len(s) : s[i].type # "load"
StatusMatchesGhc ==
  (Quiet /\ ~checking /\ Runnable /\ cbooted /\ cactive.type # "load" /\ NoLoad(cq) /\ NoLoad(wq)
   /\ wactive.type # "load" /\ \A i \in 1..Len(toC) : toC[i].req.type # "load")
    => ghcLoaded = checkedVer /\ wcid = cid

\* Liveness

CheckSettles == <>[](~checking)
RunsEnd == [](rstate # "idle" => <>(rstate = "idle"))
NotebookSettles == <>[](~nbBusy)
\* Once the visitor is done, every cell not stopped shows what it prints
\* with the modules as compiled.
NotebookCatchesUp ==
  <>[]((Runnable /\ nbMounted) =>
         \A i \in 1..Cells : cells[i].stopped \/ (~cells[i].stale /\ cells[i].ran = RunKey))
=============================================================================
