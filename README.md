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

Control path: `write-section` → watchers → KSAR → priority agenda → bounded workers. Continue a workspace with `requeue-ksar` (no trigger-key flicker). A running handler's continuation is published when the serial slot is released — idle is not "queue empty while a handler still has a next step". Handler failure marks the workspace `:failed`. Serial-per-workspace; `max-concurrency` caps parallel *workspaces*. Capabilities are root-global (COW isolates sections, not cap instances) — concurrent workspaces share the same objects.

Sections: binding an absent key (even to NIL) is a change; an equal rewrite is not. In a workspace, `:merge-fn` merges onto the inherited value when there is no local override. `run-scheduler :until-empty t` with a timeout returns without waiting for busy workers; they stay tracked on the root and the next successful drain joins them.

Board persistence is [`blackboard-journal`](https://github.com/egao1980/blackboard-journal) — not a slash system here.

OCI: `ghcr.io/egao1980/cl-systems/blackboard-protocol:0.3.1` · `capability-protocol:0.4.0` (colocated; publish both). No own 0.3.0: that tag holds an old capability-protocol image. Cookbook: [cl-stack/docs/cookbooks/blackboard.md](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/blackboard.md).

Policy: bind `*policy-chain*` around `invoke-operation` (ordered pre/post interceptors; `log-only` → `enforce`). That GF is the only public invocation path.

`decision-interceptor` thresholds on a named outcome probability, never Jev/Kev concentration. Since capability-protocol 0.4.0 the p-cuts (≥ `deny-at` → deny, ≥ `ask-at` → ask, else allow) are a policy-protocol policy with real thresholds (blackboard-protocol#18); the interceptor chain stays plain control flow. `decision-evidence` on the decision is the policy decision, so `policy-explain` / `policy-proof-text` answer "why was this invocation denied". Thresholds and p compare exactly, as `>=` does on the numbers. Offline demo:

```bash
sbcl --load examples/decision-interceptor.lisp
```

Catalogues (`defcatalogue`) are the vocabulary. Hosts (a live `(make-catalogue :llm)` or a blackboard) are where you `register-capability` / `get-capability` / `capability-supported-p`. `:world` = compute/edit/vcs/search/comms. `:llm` = generation + modalities (no provider types here).

## License

MIT — see [LICENSE](LICENSE).
