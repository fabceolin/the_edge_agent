# Deferred Work

## Dependabot dependency follow-ups (2026-08-09)

- Assign an owner and automated/time-bounded recheck for the upstream-blocked ChromaDB critical alert; reevaluate when a release outside `>=1.0.0, <=1.5.9` is available and compatible with `crewai==1.15.29`.
- Centralize repeated OpenAI/LiteLLM pins or generate them from one constraints source to reduce drift across packaging and build workflows.
- Reconcile the pre-existing `examples/requirements.txt` pin `openai==0.28` with examples that use the modern `OpenAI` client API and the package extras.

## Dependabot sweep follow-ups (2026-12-30)

- Lupa: GHSA-69v7-xpr6-6gjm lists no fixed release and the 2.7 to 2.9 changelogs do not mention a fix. `lua_runtime.py` does not use `attribute_filter`. Recheck when upstream publishes a fix.
- `cozo` pins `lz4_flex 0.10` and `rustls 0.21`; `scryer-prolog` pins `rustls 0.22`. Both are optional features. Recheck when upstream updates.
- `rust/tea-wasm-llm`: migrate `opendal` 0.50 to 0.60 to remove `jsonwebtoken 9` and `rsa 0.9`. The `Operator` builder API changed in `storage.rs`, and the browser storage tests must pass.
