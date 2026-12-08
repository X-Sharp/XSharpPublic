# Phase 1 IDE Integration, Pauses in the Editor Tail and the Dropdown Wait (OI-151) — Report

| | |
|---|---|
| **Item** | OI-151 (`../open-items.md`): pauses of the parse thread in the ON step tail, and the dropdown refresh's wait for the UI thread on the new path |
| **Parent reports** | `2026-10-31-parser-phase1-oi141-keystroke-tail-report.md` §6, `2026-10-31-parser-phase1-oi140-apply-wait-report.md` §6 |
| **Branch** | local `feature/parser-phase1-diff`: log fields `tid=` / `qpc=` in `5a36c24387`; not pushed |
| **Evidence** | `phase1-evidence/oi151/`: `etwan.txt` (analysis of the trace), `editdelay.txt` (edit-to-refresh delays from three logs), and the two throwaway scripts that made them (`etwan.cs`, a TraceEvent console program; `editdelay.py`); the 6.1 GB trace is not kept |
| **Status** | Spike done: both questions answered (§3, §4); no code change for either. Decision 2026-11-01 (user): OI-151 closed, no GC counters for convert and apply, next OI-134 |

## 1. Summary

**The parse thread's tail is garbage collection of the whole VS process, plus the full reparses of OI-134.** Of the 70 steps
over 30 ms in a traced ON replay, 52 had the runtime suspended for a GC while the step ran. In those steps the parse
thread was off the CPU for 2,379 ms in total, all of it during a suspension and with the wait reason of a runtime
suspension. The GCs are mostly gen1 collections that block the process for about 85 ms. They hit whichever part of the
step is running, which is why the slow parts were spread over reparse, adapter, convert and apply. The log counted them
in only 2 cases, because `gc=` covers the reparse alone and `agc=` the adapter alone. Convert and apply have no counter.
The rest of the slow steps is work: the 16 of them checked one by one are full reparses (`incremental=False`, about
25 ms reparse and 14 ms adapter), the fallbacks of OI-134. There is no CPU contention: 5 ms in the ready queue across
all 70 steps.

**The dropdown wait is VS's scheduling, not a busy UI thread, and the refresh does not arrive later than on the old
path.**
- The UI thread was idle in its message loop for 90 % of the wait windows.
- The refresh runs as a JTF continuation through the WPF dispatcher queue, at the priority VS gives such work. Measured
  from the edit, it runs no earlier than about 90 ms after the edit (p10 89, p50 92 ms).
- The new path finishes its parse at a p50 of 68 ms after the edit, so it posts the refresh before that floor and waits
  for it.
- The old path finishes its parse at a p50 of 133 ms after the edit, after the floor, so its refresh does not wait.
- From the edit, the new path's refresh runs earlier: p50 92 ms against 139 ms.
- The wait the OI-140 split reported is therefore real, but it is not a delay the user sees.

## 2. Run

- **Build:** Release of `5a36c24387`, which adds the OS thread id (`tid=`) and a QPC stamp (`qpc=`) to both
  classifier parse lines and to the dropdown refresh line. Deployed to the VS 2022 Exp hive with the package's pkgdefs:
  the hive held another build's registration for assembly version 3.0.2.0, and the configuration was refreshed with
  `devenv /rootsuffix Exp /updateconfiguration`.
- **Replay:** concat-vo.prg with the new parser, the first 1,000 timed inserts of the 5,000-insert list (2,200 parses
  including warm-up and undo). devenv was pinned to 0xFFFF. The assembly check passed and the replay files were
  unchanged.
- **Trace:** WPR `-start CPU -start DotNET -filemode`, started by the user in an elevated shell. It holds context
  switches, ready-thread events and CPU samples with stacks, CLR events including GC suspensions, and the CLR rundown.
  The run took 347 s and the trace is 6.1 GB.
- **Under the trace** the step was p50 / p95 12.10 / 35.58 ms, against 11.02 / 45.65 ms in the 5,000-insert run without
  ETW (OI-141 report §6). The slow steps were spread the same way: of the 70 steps over 30 ms, the part over 10 ms was
  the reparse in 18, the adapter in 24, convert in 23 and apply in 21, and 2 counted a collection.
- **Matching:** every step and refresh is placed in the trace by its thread and its QPC window. A step's window is
  `[qpc − total, qpc]`. A refresh's wait window is `[qpc − wait − work, qpc − work]`. A test trace (CLR events only,
  20 inserts) had confirmed that the log's QPC and the trace's timestamps share one clock.
- **Symbols:** managed method names come from the rundown. NGen images were resolved from PDBs generated on the machine,
  and nothing was downloaded. Native frames stay unresolved (module only).

## 3. The parse thread in slow steps

The step totals of the 70 steps over 30 ms add up to 4,039 ms. The other columns are times of the parse thread inside the
same step windows, from the trace:

| Steps (from `etwan.txt`) | count | sum of step totals | parse thread running | waiting | in the ready queue | EE suspended during the step |
|---|---:|---:|---:|---:|---:|---:|
| over 30 ms | 70 | 4,039.0 | 1,595.5 | 2,438.5 | 5.0 | 2,383.8 in 52 steps |
| up to 15 ms | 865 | 10,482.2 | 10,197.5 | 284.4 | 0.3 | 8.1 in 8 steps |

- In the slow steps, 2,378.5 ms of the 2,438.5 ms off the CPU have the wait reason `UserRequest`, which is how a
  runtime suspension shows. 2,379.5 ms of the suspensions fall into time the parse thread was off the CPU.
- The thread that woke the parse thread is the CLR inside devenv, in 54 of the waits (GC restart).
- **The collections behind the slow steps:**
  - EE suspensions overlapping slow steps: 17 `SuspendForGC` (1,449.7 ms, about 85 ms each) and 37 `SuspendForGCPrep`
    (934.1 ms; the suspensions of background gen2 collections).
  - GCs started inside slow steps: 11 gen1 non-concurrent, 3 gen0, 2 background gen2, 1 gen1 foreground, all
    triggered by allocation (`AllocSmall`, `AllocLarge`).
  - A collection is triggered by an allocation of any thread in the process, not only the parse thread's.
- The suspended parse thread is in whatever part it was running. In the listed slow steps the part that grows is in
  turn the reparse, the adapter, convert or apply, with the suspension nearly equal to the growth (e.g. v1523: convert
  163.5 ms, suspended 160.3 ms).
- Slow steps without a suspension: of the 60 slow steps listed one by one, 16 had none. All 16 are full reparses
  (`incremental=False`, `built=0`) of about 50 ms of CPU (reparse about 25 ms, adapter 13–15 ms). These are OI-134.
- Running time in a slow step with a suspension is about 12 ms, the same as a fast step: the work is unchanged, the
  step is stopped.
- **Why the log missed them:** `IdeUpdateStats.Gen*` counts collections around the reparse and `AdapterGen*` around
  the adapter (OI-141). Convert and apply have no counter, and a background gen2 collection that started before the
  window can still suspend inside it. 52 suspended steps against 2 counted ones in this run is that gap, not
  collections that do not exist.

## 4. The dropdown refresh's wait

- **The UI thread during the 2,200 wait windows** (`etwan.txt`): the waits add up to 58,326.7 ms (windows can overlap).
  The UI thread was running for 4,784.7 ms, waiting for 52,504.1 ms and in the ready queue for 1,037.9 ms.
- **Where it waits:** its wait stacks are the VS message loop (`msenv`, `user32`) and the WPF dispatcher's own wait.
  The waits end with window messages (`win32k`).
- **What it runs in between:** editor work that follows any edit, such as the overview margin (`SourceImageMarginElement.DoFormat`),
  line formatting and classification aggregation, layout and render, about 8 % of the windows.
- **How the refresh is dispatched:** inside `DropDownClient` it is always reached the same way, as a
  `JoinableTaskFactory` continuation run by `Dispatcher.ProcessQueue` from a `DispatcherOperation`. So it is queued at
  the priority VS gives such work, not run at once.
- **Timing measured from the edit** (`editdelay.txt`, ms, from log time stamps):

  | | parse end − edit p50 | refresh runs − edit p10 / p50 / p90 | wait p50 |
  |---|---:|---:|---:|
  | ON, this run | 68.0 | 89.4 / 92.5 / 154.7 | 25.0 |
  | ON, OI-141 run (5,000 inserts) | 87.0 | 91.9 / 109.9 / 171.9 | 25.2 |
  | OFF, OI-141 run (5,000 inserts) | 133.0 | 111.1 / 139.2 / 197.2 | 0.3 |

- The refresh does not run before about 90 ms after the edit on either path. The new path posts it before that point and
  waits. The old path posts it after that point and does not wait.
- **What the user sees:** the dropdown on the new path updates about 47 ms sooner after a keystroke than on the old path
  (p50).
- **Not determined:** what sets the floor. Candidates are WPF deferring background-priority work while input is pending,
  and VS's own idle scheduling. Either way it is not caused by the extension, and it would only matter if the dropdown
  had to update sooner than the old path does.

## 5. Conclusion and next step (decision for the user)

- OI-151 is answered; neither finding is a defect of the new path.
- Most of the parse thread's tail is GC of the VS process. Fix A of OI-141 has already halved the parse's own share of
  the allocation. The rest of the tail is OI-134.
- The dropdown wait is VS scheduling, and the refresh is earlier than on the old path.
- **Options:**
  - **Close OI-151** with this report.
  - **Optional diagnostic:** GC counters for convert and apply in the log line, so that later runs see every collection
    without a trace.
  - **Next item:** OI-134, the full reparses in the insert-undo chain. They are the part of the tail that is the
    parser's own work, at about 1.6 % of the parses in this run (35 of 2,201 parse lines, the first full parse and the
    warm-up included).
