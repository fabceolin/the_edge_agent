# BMAD Epic Waves — Modo Padrão: Ondas Rápidas no AGY + Batch Review Final com Fallback para Claude Code

Este guia documenta a configuração padrão recomendada para executar épicos inteiros com `examples/workflows/bmad-epic-waves.yaml`:

- **Fase 1 (Ondas de implementação):** executa todas as stories em paralelo por dependências no **AGY** (roteamento balanceado Gemini 4), **sem code review por story** e **sem rodar a suíte completa em cada worktree** (`review_mode: "batch_end"`, `defer_tests: true`). Cada story roda apenas seus testes direcionados + linter, commita e integra no branch alvo com status `review`.
- **Fase 2 (Batch Review Final):** depois que todas as ondas integram, roda a suíte completa do repositório uma única vez no `HEAD` consolidado e dispara um **batch code review paralelo, estritamente read-only e cross-model** no **AGY (`claude-opus-5-5-high`)** com **fallback automático para Claude Code (`claude-opus-5`)** em caso de `429`/quota, timeout ou saída incompleta — seguido de correção consolidada, re-teste, Rodada 2 de verificação e promoção automática das stories `APPROVED` para `done`.

> **Por que usar este modo como padrão?**
> Rodar 3 ciclos de review + suíte completa dentro de cada worktree serializa trabalho, multiplica o tempo total em épicos com 10–60 stories e perde visão de integração entre stories. Com `review_mode: "batch_end"` + `defer_tests: true`, as ondas avançam na velocidade máxima do grafo de dependências e o revisor adversarial enxerga o **`HEAD` integrado real** (pegando mismatches entre stories, migrations, contratos compartilhados e regressões de integração de uma vez só).

---

## 1. Setup Padrão (Copy-Paste)

### Pré-requisitos

- Ambiente TEA instalado em `/home/ubuntu/src/the_edge_agent/.venv/bin/tea`
- CLIs autenticadas no `PATH`: `agy` (primário de dev, review e fix) e `claude` (fallback automático de review)
- `tmux` instalado (usado pelo `tea run --from-dot` para as ondas)
- Variáveis recomendadas em toda execução:
  - `TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea`
  - `TEA_SHELL_VERBOSE=1` (streaming em tempo real nas janelas do `tmux`)

### Arquivo de entrada padrão (`input-batch-end.json`)

Salve um JSON de entrada por rodada (ex.: `~/.local/state/<projeto>/epic-30/input.json`) em vez de escapar JSON longo no shell:

```json
{
  "arg": "epic-30",
  "repo_path": "/caminho/absoluto/do/repo",
  "review_mode": "batch_end",
  "defer_tests": true,
  "dev_harness": "agy",
  "review_harness": "agy",
  "review_model": "claude-opus-5-5-high",
  "review_fallback_harness": "claude",
  "review_fallback_model": "claude-opus-5",
  "dot_max_parallel": 4,
  "batch_review_max_stories": 4,
  "batch_review_max_parallel": 4,
  "batch_review_max_rounds": 2,
  "batch_review_auto_fix": true,
  "batch_review_output_dir": "/tmp/tea-epic-waves/batch-review-epic-30",
  "run_retrospective": true,
  "flip_epic_status": true
}
```

> **Dica de `arg`:** use `"epic-30"` (um épico), `"111,112,113"` (vários épicos selecionados) ou `"pending"` (todas as stories não-`done` do `sprint-status.yaml`). Para testes de projeto com setup específico (ex.: ativar `.venv` do checkout principal), adicione `"test_command": "..."`.

### Passo 1 — Plano a seco (`dry_run: true`)

Sempre rode um plano a seco primeiro para conferir candidatas, arquivos de story faltantes, ondas, roteamento Gemini 4 e os **lotes projetados do batch review final**:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/caminho/absoluto/do/repo","dry_run":true,"review_mode":"batch_end","defer_tests":true,"dev_harness":"agy","review_harness":"agy","review_fallback_harness":"claude","batch_review_max_stories":4,"batch_review_max_parallel":4,"batch_review_max_rounds":2}'
```

O log do `dry_run` imprime:
- `Review mode: batch_end — ondas sem review por story (max_review_cycles=0, handoff=manual); ...`
- `Testes: defer_tests=true — cada story roda apenas testes direcionados no worktree; a suíte completa (...) roda no final.`
- `Plano projetado de batch review final (N lote(s)):` com cada `B01-epic-...` e o provider primário.

### Passo 2 — Execução completa

Via JSON inline (um épico):

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/caminho/absoluto/do/repo","review_mode":"batch_end","defer_tests":true,"dev_harness":"agy","review_harness":"agy","review_fallback_harness":"claude","batch_review_max_stories":4,"batch_review_max_parallel":4,"batch_review_max_rounds":2}'
```

Ou usando o arquivo `input-batch-end.json`:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input "$(cat input-batch-end.json)"
```

---

## 2. Como o Fluxo Funciona Ponta a Ponta

```mermaid
flowchart TD
    A["discover_epic + prep + graph_llm + build_waves"] --> B["run_waves (tmux DOT)<br/>AGY Gemini 4 balanceado<br/>max_review_cycles=0 · defer_tests=true"]
    B --> C["Fila de merge in-flight (flock)<br/>cada story integra e marca status 'review'"]
    C --> D["merge_worktrees + resolve_conflicts + migration_dag + mark_done"]
    D --> E["batch_review: Suíte completa no HEAD (defer_tests=true)"]
    E --> F["batch_review Rodada 1<br/>Lotes paralelos read-only<br/>AGY claude-opus-5-5-high -> fallback Claude Code claude-opus-5"]
    F --> G{"Todas APPROVED<br/>e suíte verde?"}
    G -- "Sim" --> J["Promove APPROVED: review -> done<br/>commit --only sprint-status.yaml"]
    G -- "Não (CHANGES_REQUESTED ou suíte vermelha)<br/>e auto_fix=true e rodada < max_rounds" --> H["Fix Agent consolidado<br/>AGY gemini-4-neon-xhigh<br/>corrige achados + testes de regressão + commit"]
    H --> I["Validação determinística do commit + suíte completa<br/>Rodada 2: re-verifica corrigidas + stories com arquivos sobrepostos"]
    I --> G
    G -- "Não (esgotou rodadas, auto_fix=false ou BLOCKED/ERROR)" --> K["Promove só APPROVED (se sem halt fail-closed)<br/>mantém pendentes em 'review' + gera batch-review-report.md"]
    J --> L["verify_epic<br/>reusa verde da suíte se só sprint-status.yaml mudou"]
    K --> L
    L --> M{"all_done == true?"}
    M -- "Sim (épico único)" --> N["retro_run + epic-N -> done + summary"]
    M -- "Não" --> O["summary (lista pendentes e caminho do relatório)"]
```

### Detalhe de cada etapa no modo padrão

1. **Roteamento de modelos nas ondas (`dev_harness: "agy"`, `auto_model: true`):**
   - O agente de grafo classifica complexidade + flags de risco de cada story e seleciona automaticamente entre `gemini-4-hydrogen-low` (`trivial`), `gemini-4-hydrogen-medium` (`small`), `gemini-4-carbon-medium` (`standard`), `gemini-4-carbon-high` (`transversal`), `gemini-4-neon-high` (`high_risk`) e `gemini-4-neon-xhigh` (`frontier`), com `finish` em `gemini-4-hydrogen-low`.
   - `review_mode: "batch_end"` força automaticamente `max_review_cycles=0` e `review_handoff="manual"` nas ondas, mesmo que você não passe esses campos explicitamente.
   - `defer_tests: true` instrui `dev_story` e `finish_story` a rodarem apenas os testes direcionados dos arquivos novos/alterados + linter no worktree, deixando o `test_command` completo do repositório para o final.

2. **Agrupamento em lotes no `batch_review`:**
   - Todas as stories integradas nesta rodada com status `review` (`marked_review`) são ordenadas numericamente por épico e story (`111-2` antes de `111-10`).
   - Épicos grandes são divididos em lotes balanceados de no máximo `batch_review_max_stories` stories (ex.: 11 stories com limite 4 → `[4, 4, 3]`; 5 stories → `[3, 2]`), evitando lotes residuais de 1 story.

3. **Revisão paralela read-only + fallback automático AGY → Claude Code:**
   - Cada lote roda no `HEAD` atual com 6 lentes adversariais (ACs/invariantes, segurança/PII/segredos, fail-closed/concorrência/idempotência, integração cross-story, infra/SQL/migrations/runbooks, lacunas de verificação) e filtro anti-ruído (apenas `CRITICAL`, `HIGH` e `MEDIUM` verificados no disco com `arquivo:linha`).
   - Se o AGY (`claude-opus-5-5-high`) falhar com `429 RESOURCE_EXHAUSTED`, timeout, exit code != 0 ou tabela de veredito incompleta, o lote faz **failover automático** para `claude -p --model claude-opus-5 --effort high --disallowedTools Edit Write NotebookEdit --dangerously-skip-permissions`.

4. **Correção consolidada + re-verificação com detecção de sobreposição:**
   - Se houver stories `CHANGES_REQUESTED` (ou se a suíte pré-review tiver falhado com `defer_tests: true`) e `batch_review_auto_fix: true` com `rodada < batch_review_max_rounds`:
     - Um agente de fix (`batch_review_fix_harness: "agy"`, `gemini-4-neon-xhigh` por padrão) recebe todos os achados verificados + eventual falha da suíte, corrige, adiciona testes de regressão e commita somente os arquivos tocados.
     - O orquestrador valida deterministicamente o commit e roda `test_command`.
     - A Rodada `r+1` re-verifica todas as stories que estavam `CHANGES_REQUESTED` **e também** qualquer story já `APPROVED` cujos arquivos alterados se sobreponham aos arquivos tocados pelo commit de fix.

5. **Promoção e fechamento do épico:**
   - Apenas stories `APPROVED` são promovidas de `review` → `done` em `sprint-status.yaml` via `git commit --only` (preservando comentários e validando YAML).
   - O `verify_epic` reaproveita o resultado verde da suíte já medida pelo `batch_review` se apenas `sprint-status.yaml` tiver mudado desde o `HEAD` verificado (evitando rerodar uma suíte longa à toa); se qualquer arquivo de código mudar, reexecuta `test_command`.
   - Se 100% das stories estiverem `done` e a suíte estiver verde, o épico fecha normalmente (`retro_run` + `epic-N: done` em rodadas de épico único).

---

## 3. Acompanhamento, Retomada e Execução Avulsa

### Monitorando a rodada em andamento

**Durante as ondas (`run_waves`):**

```bash
tmux list-windows -t epic-30
tmux capture-pane -p -t epic-30:<janela> -S -150
tmux attach -t epic-30   # saia com Ctrl-b d (nunca mate janelas)
```

**Durante o batch review (`batch_review`):**

```bash
# Progresso ao vivo da rodada atual
cat /tmp/tea-epic-waves/batch-review-epic-30/round-1/progress.json | jq .

# Vereditos individuais já concluídos
ls -la /tmp/tea-epic-waves/batch-review-epic-30/round-1/*.md

# Logs de erro / failover (ex.: 429 do AGY que caiu no Claude Code)
cat /tmp/tea-epic-waves/batch-review-epic-30/round-1/*.err

# Relatório final consolidado
cat /tmp/tea-epic-waves/batch-review-epic-30/batch-review-report.md
```

### Retomando um batch review interrompido ou rodando avulso

Cada lote concluído grava `<!-- reviewed_by=... model=... head=<sha> round=<n> -->` no topo de `round-N/<batch_id>.md`. Ao reexecutar apontando para o **mesmo `batch_review_output_dir`** no **mesmo `HEAD`**, os lotes já concluídos são reaproveitados automaticamente (`skipped_existing`), sem pagar de novo. Se o `HEAD` mudar, o cache é invalidado automaticamente (fail-closed).

Para rodar ou retomar o batch review avulso sobre todas as stories que estão em `review` no `sprint-status.yaml`:

```bash
/home/ubuntu/src/the_edge_agent/.venv/bin/python -m the_edge_agent.bmad_epic_waves_batch_review \
  --repo /caminho/absoluto/do/repo \
  --stories from-sprint-status \
  --review-harness agy \
  --review-model claude-opus-5-5-high \
  --fallback-harness claude \
  --fallback-model claude-opus-5 \
  --fix-harness agy \
  --max-stories 4 \
  --max-parallel 4 \
  --max-rounds 2 \
  --defer-tests \
  --test-command "make test" \
  --output-dir /tmp/tea-epic-waves/batch-review-epic-30
```

---

## 4. Referência de Parâmetros

| Parâmetro | Default | Modo padrão recomendado | Descrição |
| --- | --- | --- | --- |
| `review_mode` | `"per_story"` | `"batch_end"` | `"per_story"` mantém review por worktree; `"batch_end"` pula review nas ondas e executa batch review final. |
| `defer_tests` | `false` | `true` | Pula `test_command` completo nos worktrees (mantém testes direcionados + lint) e executa a suíte completa ao final. |
| `dev_harness` | `"agy"` | `"agy"` | Harness de criação, desenvolvimento, fix e orquestração (`agy`, `claude`, `codex`, wrapper como `claude-b`, ou `<família>:<binário>`). |
| `review_harness` | `"agy"` | `"agy"` | Harness primário do review adversarial (`agy`, `claude`, `codex`, wrapper como `claude-b`, ou `<família>:<binário>`). |
| `review_model` | `claude-opus-5-5-high` (AGY) | `"claude-opus-5-5-high"` | Modelo cross-model usado no review primário. |
| `review_fallback_harness` | `""` | `"claude"` | Fallback automático acionado somente se o reviewer primário falhar (`429`, timeout, erro ou parse incompleto). Aceita wrappers (ex.: `claude-b`) e permite failover entre contas distintas da mesma família (ex.: `claude` → `claude-b`). |
| `review_fallback_model` | default do fallback | `"claude-opus-5"` | Modelo do fallback reviewer. |
| `batch_review_providers` | `[]` | *(omitido no padrão)* | Alternativa **dual/multi-pool**: distribui lotes em round-robin entre pools paralelos com cross-fallback (ex.: `["claude", "codex"]`). |
| `batch_review_max_stories` | `4` | `4` | Máximo de stories por lote de review (agrupadas por épico em lotes balanceados). |
| `batch_review_max_parallel` | `4` | `4` | Lotes executados simultaneamente por pool. |
| `batch_review_max_rounds` | `2` | `2` | `1` = apenas review + relatório; `2` = review → fix + teste → verificação; `3` = permite segundo ciclo de fix se a Rodada 2 encontrar algo novo. |
| `batch_review_auto_fix` | `true` se `max_rounds >= 2` | `true` | Quando `false`, não altera código: promove as `APPROVED`, deixa `CHANGES_REQUESTED` em `review` e entrega o relatório. |
| `batch_review_fix_harness` | `dev_harness` | `"agy"` | Harness do agente de fix consolidado. |
| `batch_review_fix_model` | `dev_model` | `"gemini-4-neon-xhigh"` | Modelo do agente de fix consolidado. |
| `batch_review_output_dir` | `<receipts_dir>/batch-review` | path persistente opcional | Diretório dos prompts, relatórios por lote, `progress.json` e `batch-review-report.md`. Defina um path fora de `receipts_dir` se quiser retomar cache entre reinícios do `tea run`. |
| `batch_review_timeout` | `1800` | `1800` | Timeout em segundos por lote de review. |
| `batch_review_fix_timeout` | `3600` | `3600` | Timeout em segundos do agente de fix consolidado. |
| `batch_review_extra_rules` | `""` | *(opcional por repo)* | Regras extras do projeto injetadas nos prompts de review e fix (ex.: proibição de PII/CNPJ/e-mail real, proibição de chamadas de rede). |

### Variações úteis

- **Somente revisão e relatório (sem auto-fix):** defina `"batch_review_max_rounds": 1, "batch_review_auto_fix": false`. As stories `APPROVED` viram `done`; as `CHANGES_REQUESTED` ficam em `review` listadas em `batch-review-report.md`.
- **Épicos muito grandes (30–60 stories) com 2 pools paralelos:** troque `review_fallback_harness` por `"batch_review_providers": ["claude", "codex"]` (ou dicts com `workers` por pool) para dobrar o throughput paralelo mantendo cross-fallback entre os dois providers.
- **Rodada extra de verificação (3 rodadas):** use `"batch_review_max_rounds": 3` quando quiser tolerar um segundo ajuste automático caso a Rodada 2 descubra um problema introduzido pelo fix da Rodada 1.

---

## 5. Garantias Fail-Closed

O `batch_review` foi desenhado com as mesmas garantias defensivas da [fila de merge](../../examples/workflows/README-epic-waves-merge-queue.md):

| Proteção | Comportamento |
| --- | --- |
| **Árvore mutada por revisor** | Antes e depois de cada rodada, compara `(HEAD, git status --porcelain, sha256(git diff HEAD))`. Se um revisor read-only editar/criar qualquer arquivo, aborta fail-closed e **não** promove nenhuma story. |
| **Arquivos sujos de outras sessões** | O snapshot compara o **delta** antes/depois: arquivos sujos ou não rastreados que já existiam no checkout principal são preservados e não causam falso positivo. |
| **Tabela incompleta ou contraditória** | Story omitida da tabela vira `MISSING`; erro de todos os providers vira `ERROR`; linha `APPROVED` com `Critical > 0`, `High > 0` ou achado `[CRITICAL]`/`[HIGH]` no corpo é rebaixada automaticamente para `CHANGES_REQUESTED`. |
| **Story `BLOCKED`** | Nunca é auto-corrigida nem promovida; seus achados permanecem em `open_findings` mesmo após rodadas subsequentes em outras stories. |
| **Fix sem commit, sujo ou ilegal** | Se o agente de fix sair != 0, não avançar `HEAD`, reescrever histórico, deixar arquivos novos sem commit ou alterar `sprint-status.yaml`, aborta fail-closed sem promover nada. |
| **Suíte vermelha pós-fix** | Se `test_command` falhar após o fix, nenhuma story é promovida para `done` mesmo que a revisão de código aprove o diff. |
| **Lock cross-run contínuo** | O `batch_review` roda dentro do `flock` tomado em `integrate_lock` (com heartbeat por rodada), impedindo que outra invocação do workflow altere o checkout principal durante a revisão ou o fix. |

---

## 6. Mapa de Arquivos

- Workflow principal: `examples/workflows/bmad-epic-waves.yaml`
- Subgraph por story (`defer_tests`): `examples/workflows/bmad-story-cycle.yaml`
- Motor do batch review e CLI standalone: `python/src/the_edge_agent/bmad_epic_waves_batch_review.py`
- Skill do agente: `examples/skills/bmad-epic-waves/SKILL.md`
- Suíte de testes do batch review: `python/tests/test_bmad_epic_waves_batch_review.py`
- Documentação da fila de merge: `examples/workflows/README-epic-waves-merge-queue.md`
