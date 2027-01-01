# blackboard-protocol

AI-agnostic **KSAR blackboard** + **CLOS capabilities** for [cl-stack](https://github.com/egao1980/cl-stack).

Extract of Demiurge **core** (sections, watchers, priority agenda, COW workspaces, `requeue-ksar`). **Zero** `mcp-protocol` / `a2a-protocol` / `ag-ui-protocol` / `llm-protocol` deps. Wire adapters live elsewhere.

| System | Role |
|--------|------|
| `blackboard-protocol` (`stack-blackboard`) | Sections, watchers, KSAR loop, COW workspaces |
| [`blackboard-journal`](https://github.com/egao1980/blackboard-journal) | `task-protocol` journal adapter (own repo) |
| `capability-protocol` (`stack-capability`) | `defcapability` / `defcatalogue` + query GFs (`get-capability`, `capability-supported-p`) |

Briefs: [`blackboard.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/blackboard.md) · [`capability.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/capability.md) ([#192](https://github.com/egao1980/cl-stack/issues/192)–[#194](https://github.com/egao1980/cl-stack/issues/194)).

```lisp
(asdf:load-system "blackboard-protocol")
(asdf:load-system "capability-protocol")

(let ((bb (stack-blackboard:make-blackboard :max-concurrency 2)))
  (stack-blackboard:watch bb :id 'echo :requires '(:ping)
                          :handler (lambda (board ksar)
                                     (declare (ignore ksar))
                                     (stack-blackboard:write-section
                                      board :pong
                                      (stack-blackboard:read-section board :ping))))
  (stack-blackboard:write-section bb :ping 1)
  (stack-blackboard:run-scheduler bb :until-empty t)
  (stack-blackboard:read-section bb :pong))
```

Control path: `write-section` → watchers → KSAR → priority agenda → bounded workers. Continue a workspace with `requeue-ksar` (no trigger-key flicker). A running handler's continuation is published when the serial slot is released — idle is not "queue empty while a handler still has a next step". Handler failure marks the workspace `:failed`; the error goes on the root's capped log (`blackboard-errors`, newest first, at most `*blackboard-error-limit*`), never into a section. `:max-steps` counts every handler run in the workspace, watcher-triggered ones too: when it is spent the workspace becomes `:exhausted` and its queued KSARs are dropped. Serial-per-workspace; `max-concurrency` caps parallel *workspaces*. Capabilities are root-global (COW isolates sections, not cap instances) — concurrent workspaces share the same objects.

Sections: binding an absent key (even to NIL) is a change; an equal rewrite is not. In a workspace, `:merge-fn` merges onto the inherited value when there is no local override; `remove-section` hides the inherited value and the merge removes it from the parent. `merge-workspace` refuses a stopped workspace (`:failed`, `:cancelled`, `:discarded`, `:exhausted`) with `workspace-error`; restart `continue` merges anyway. `run-scheduler :until-empty t` with a timeout returns without waiting for busy workers; they stay tracked on the root and the next successful drain joins them.

`:merge-fn` is not called for an unbound section: there is no old value to merge onto, and the value is stored as it is.

**Several sections in one step** (0.6.0): `update-sections` calls a function with an update object while the board's lock is held. The section functions on that object read the board with the update's own writes on top and stage writes and removals; all of them are committed together when the function returns, and nothing is committed on a non-local exit. No other thread reads or writes the board in between. Each watcher that requires a changed section then fires once, with a context read at the commit.

```lisp
(stack-blackboard:update-sections
 bb (lambda (u)
      (let ((task (pop (stack-blackboard:read-section u :queue))))
        (stack-blackboard:write-section u :queue (stack-blackboard:read-section u :queue))
        (stack-blackboard:write-section u :running task :merge-fn #'cons)
        task)))
```

Inside the function use only the update object: a write to the board itself signals `blackboard-error`. `write-section` and `remove-section` are each one such update. `merge-workspace` is one too: all of the workspace's writes and removals or none, parent watchers fire once each. With `:fail-on-conflict` the conflict handler runs outside the parent's lock and may read the parent; an answer is committed only while the parent still has the value the conflict showed, else the conflicts are raised again.

`update-sections` also takes the changes as a list (0.7.0), `((:write key value) (:remove key))`: one update, returns `T`. A board in another process cannot be given a function, so this form works on a local board and on the remote one of [`blackboard-wire`](https://github.com/egao1980/blackboard-wire).

**What a workspace changed** (0.9.0): `(workspace-changes ws)` is the same kind of list, the workspace's own writes and removals without what it inherits, for a caller that merges by rules of its own.

**Section-write interceptors** (0.6.0): `(add-section-write-interceptor bb id function)` has `function` see every write and removal on the board and its workspaces before it is committed, as `(function board changes)`, once per update, with one `section-change` per section (`section-change-kind` `:write` or `:remove`, `-key`, `-value`, `-old-value`, `-old-bound-p`; `make-section-change` makes one, 0.7.0). It refuses by a non-local exit, usually `(error 'section-write-refused :changes … :message …)`: then no section changes and no watcher fires. Interceptors run in the order added, under the board's lock, so they must be quick and must not touch the board. `remove-section-write-interceptor`, `list-section-write-interceptors`.

With `blackboard-journal` 0.1.0 a direct `update-sections` is not journaled, and a merge is journaled as the merge event alone (replay redoes it); `write-section` and `remove-section` are journaled as before.

**Which KSAR runs next** (0.8.0): the one with the highest priority, the oldest of these first. `(setf (blackboard-ksar-chooser bb) function)` has a function decide instead. When a KSAR can start and more than one could, `function` gets the root board and the list of those, in agenda order, and returns one of them. Any other value keeps the agenda order, and so does an error, which goes to `blackboard-errors`. No lock of the board is held, so it may read and write sections; it must not run the scheduler. NIL takes it off.

Board persistence is [`blackboard-journal`](https://github.com/egao1980/blackboard-journal) — not a slash system here.

OCI: `ghcr.io/egao1980/cl-systems/blackboard-protocol:0.9.0` · `capability-protocol:0.6.1` (colocated; publish both). No own 0.3.0: that tag holds an old capability-protocol image. Cookbook: [cl-stack/docs/cookbooks/blackboard.md](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/blackboard.md).

Policy: bind `*policy-chain*` around `invoke-operation` (ordered pre/post interceptors; `log-only` → `enforce`). `invoke-operation` runs only operations the capability declares (`capability-operations`); anything else is `unknown-operation` before any interceptor sees it. Interceptors see only calls made through `invoke-operation`: calling an operation generic function directly skips the chain. An `:ask` decision signals `policy-ask`; answer it with `continue`, `use-value` or `decline`. Unanswered, it is denied (`policy-denied`) in `:enforce` mode and proceeds in `:log-only` mode.

The chain follows the work to other threads: a KSAR carries `*policy-chain*` from where it was queued (`write-section`, `enqueue-ksar`, `requeue-ksar`), else from where the scheduler was started, to its worker. So `with-policy-chain` around `run-scheduler` holds for every handler (capability-protocol 0.6.0; before that the worker saw no chain and a denied operation ran). A `policy-ask` handler bound outside the scheduler is not visible in the worker: answer inside the handler, or the operation is denied. For your own special variables: `(pushnew '*my-var* blackboard-protocol:*ksar-dynamic-variables*)`. Threads you start yourself carry nothing.

`decision-interceptor` thresholds on a named outcome probability, never Jev/Kev concentration. Since capability-protocol 0.4.0 the p-cuts (≥ `deny-at` → deny, ≥ `ask-at` → ask, else allow; no probability for the outcome → deny, since 0.6.0) are a policy-protocol policy with real thresholds (blackboard-protocol#18); the interceptor chain stays plain control flow. `decision-evidence` on the decision is the policy decision, so `policy-explain` / `policy-proof-text` answer "why was this invocation denied". Thresholds and p compare exactly, as `>=` does on the numbers. Offline demo:

```bash
sbcl --load examples/decision-interceptor.lisp
```

Catalogues (`defcatalogue`) are the vocabulary. Hosts (a live `(make-catalogue :llm)` or a blackboard) are where you `register-capability` / `get-capability` / `capability-supported-p`. `:world` = compute/edit/vcs/search/comms. `:llm` = generation + modalities (no provider types here).

## License

MIT — see [LICENSE](LICENSE).
