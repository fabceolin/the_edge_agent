# BMAD Epic Waves: execução por dependência e review no fim

Este guia descreve a operação de `examples/workflows/bmad-epic-waves.yaml`. O workflow é o motor único para épicos BMad. Todos os harnesses usam a mesma skill, em `examples/skills/bmad-epic-waves/SKILL.md`.

Sem opções, uma execução tem duas fases:

- **Fase 1, stories:** cada story começa quando as dependências dela terminam e há vaga. Ela roda só testes direcionados e linter, commita e integra no branch atual com status `review`.
- **Fase 2, review no fim:** a suíte completa roda uma vez no `HEAD` integrado. Depois, revisores read-only avaliam as stories em lotes. O workflow corrige os achados, repete o review e promove as stories `APPROVED` para `done`.

> **Requisito:** o YAML precisa de uma versão do `tea` mais nova que a 0.10.1. Uma versão mais antiga rejeita a opção `--dot-schedule`. Para conferir, execute `tea run --help` e procure essa opção.

Quem vem do workflow em JavaScript encontra a tabela de argumentos em [bmad-epic-waves-js-migration.md](./bmad-epic-waves-js-migration.md).

### Padrões que mudaram

| Entrada | Padrão antigo | Padrão atual |
| --- | --- | --- |
| `review_mode` | `per_story` | `batch_end`. Com `max_review_cycles` ou `review_handoff` e sem `review_mode`, vale `per_story`. |
| `defer_tests` | `false` | `true` em `batch_end`, `false` em `per_story`. |
| `stop_on_wave_failure` | `true` | `false`. Uma falha bloqueia só os descendentes da story. |
| Início das stories | Por onda | Por dependência. Com `integrate_in_flight: false`, volta a ser por onda. |
| `batch_review_output_dir` | `<receipts_dir>/batch-review` | Diretório dentro do git common dir. Veja a seção 4. |
| Retrospectiva com vários épicos | Não rodava | Uma retrospectiva geral por execução, que fecha todo épico completo. |

---

## 1. Como executar

### Pré-requisitos

- O `tea` em `/home/ubuntu/src/the_edge_agent/.venv/bin/tea`, na versão exigida acima.
- As CLIs autenticadas no `PATH`. O padrão usa `agy` para desenvolvimento, review e correção.
- `tmux`, que hospeda as stories.
- O repositório alvo no branch que deve receber os merges. O workflow usa sempre o branch atual.
- As variáveis `TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea` e `TEA_SHELL_VERBOSE=1`. A segunda mostra a saída dos agentes no tmux em tempo real.

### Passo 1: plano a seco

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/caminho/absoluto/do/repo","dry_run":true}'
```

O plano a seco não executa story nem cria worktree. Sem `deps`, ele chama um modelo para inferir o grafo. O log mostra:

- as candidatas, as ondas e as dependências;
- a política de review e o motivo: `Política de review: review_mode=batch_end, defer_tests=True (...)`;
- os lotes projetados do review, com o lote `INTEGRATION` quando há mais de um lote;
- o modelo de cada story, com `auto_model` ligado.

Evite um plano a seco no mesmo repositório durante uma execução. Os arquivos temporários são separados. Mas, sem `deps`, o plano inicia um agente com permissão de escrita no mesmo checkout.

### Passo 2: execução

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/caminho/absoluto/do/repo","review_fallback_harness":"claude"}'
```

**O código de saída 0 não significa épico completo.** Leia o resumo: o título é "ÉPICO CONCLUÍDO" ou "EXECUÇÃO INCOMPLETA". Em um script, acrescente esta opção ao `tea run` para receber o código 1 em uma execução incompleta:

```bash
--fail-on-state 'final_status=incomplete'
```

Uma execução que para antes, por exemplo sem o lock, tem outro `final_status` e ainda sai com 0. Só `completed` significa épico completo. Com vários épicos, uma recusa do fechamento resulta em `incomplete`.

O fallback é opcional e não tem valor padrão. Sem ele, uma falha do único revisor deixa o lote com veredito `ERROR`.

Formas de `arg`:

| Valor | Seleção |
| --- | --- |
| `"epic-30"` ou `"30"` | Um épico. |
| `"8,29"` | Uma lista explícita de épicos. |
| `"all"` ou `"pending"` | Toda story que não está `done`. Um épico sem story candidata fica fora da execução. |

### Acompanhamento

A sessão do tmux tem o nome da chave da execução: `epic-30`, `epics-8-29` ou `epics-all`.

```bash
tmux list-windows -t epic-30
tmux capture-pane -p -t epic-30:<janela> -S -150
tmux attach -t epic-30   # saia com Ctrl-b d; nunca mate janelas
```

Durante o review, os arquivos ficam no diretório da seção 4. `round-N/progress.json` mostra o andamento, e `round-N/<lote>.err` mostra as falhas de provider.

---

## 2. Como o fluxo funciona

```mermaid
flowchart TD
    A["Descoberta, criação de stories, grafo"] --> B["run_waves: stories no tmux<br/>cada uma começa quando as dependências terminam"]
    B --> C["Fila de merge (flock)<br/>a story integra com status review"]
    C --> E["batch_review: suíte completa no HEAD"]
    E --> F["Rodada de review read-only<br/>lotes + passe de integração"]
    F --> G{"Tudo APPROVED,<br/>suíte verde e<br/>passe válido?"}
    G -- "Não, e há rodada" --> H["Agente de correção: commit + suíte"]
    H --> F
    G -- "Não, sem rodada e<br/>suíte verde" --> K["Promove só as APPROVED<br/>relatório com o comando de repetição"]
    G -- "Interrupção, ou suíte<br/>vermelha sem rodada" --> X["Não promove nenhuma story<br/>relatório com o comando de repetição"]
    G -- "Sim" --> J["Promove review -> done"]
    J --> L["verify_epic: calcula os épicos completos"]
    K --> L
    X --> L
    L -- "Ao menos um completo" --> N["Uma retrospectiva + fechamento"]
    L -- "Nenhum completo" --> O["Resumo"]
    N --> O
```

### Falha de uma story

- Uma falha bloqueia só os descendentes da story. As outras continuam.
- Com `auto_model` ligado, o workflow repete cada story que falhou uma vez, na rota de modelo seguinte. Uma story sem classificação, ou já na rota mais alta, não tem repetição.
- As stories bloqueadas não voltam na mesma execução, mesmo quando a repetição resolve a falha. Elas rodam na próxima.
- Antes da repetição, o workflow salva o trabalho da tentativa no branch `attempt/<key>/<sha>`, com os arquivos não commitados. Se não consegue salvar, ele não limpa a worktree nem repete a story. Arquivos ignorados pelo git não são salvos.
- O resumo separa as stories que falharam, as bloqueadas por uma dependência, as que não começaram e os conflitos de merge.
- Com `stop_on_wave_failure: true`, nenhuma story nova começa depois da primeira falha. As ativas terminam.

### Worktree de uma execução anterior

| Estado da worktree | O que a nova execução faz |
| --- | --- |
| Limpa, com commits | Reaproveita. |
| Com commits e arquivos não commitados | Não começa. |
| Limpa, sem commits próprios | Recria. |
| Sem commits próprios, com arquivos não commitados | Preserva. Só essa story e os descendentes param. |
| Caminho com arquivos que não é uma worktree registrada, ou que o git não consegue ler | Preserva. Só essa story e os descendentes param. |

Para continuar, commite os arquivos na worktree, ou remova a worktree à mão. Arquivos ignorados pelo git não contam: a recriação os apaga.

### Conflito resolvido por agente

Se a suíte falha depois da resolução, o workflow desfaz só essa resolução com `git reset --keep`. Esse comando mantém as suas edições em outros arquivos. Se o git recusa, nada é descartado, a execução para sem promover stories, e o resumo mostra como continuar.

### Rodadas do review

1. As stories são agrupadas por épico, em lotes de no máximo `batch_review_max_stories`.
2. Cada lote usa um provider. Uma falha, um timeout, uma tabela incompleta ou um achado ilegível aciona o próximo provider configurado.
3. Com stories `CHANGES_REQUESTED` ou suíte vermelha, um agente de correção commita as mudanças. Isso exige `batch_review_auto_fix` e uma rodada disponível.
4. A rodada seguinte revê as stories reprovadas. Ela também revê as aprovadas que têm arquivos em comum com a correção.
5. Só as stories `APPROVED` passam para `done`. Uma suíte vermelha ou uma interrupção impede toda promoção.

---

## 3. Passe de integração

Um lote vê só as stories dele. O passe de integração é mais um revisor read-only, que procura defeitos **entre** stories: contratos, schemas, migrations, rotas, configuração e lógica duplicada. Ele lê o intervalo desde o commit anterior ao primeiro merge até o `HEAD`.

O passe roda quando:

- a primeira rodada tem mais de um lote; ou
- a execução herda ou continua um registro com o passe pendente; ou
- o código mudou, ou entrou outra story, depois do último passe válido da mesma execução registrada.

Uma execução com uma única story e sem herança não precisa do passe. Quando o passe é devido, ele roda em paralelo com os lotes, em cada rodada.

O revisor responde com um único bloco JSON. A leitura é estrita: uma chave a mais, uma story sem veredito ou um segundo bloco JSON invalida a resposta inteira. O workflow tenta então o próximo provider.

Efeito do resultado:

- Um achado reabre todas as stories que ele cita, mesmo que o lote as tenha aprovado.
- **Sem um passe válido, nenhuma story é promovida.** Isso vale quando todos os providers falham e quando não há um commit base utilizável.
- Com `batch_review_integration_pass: false`, o passe não roda e não é exigido. Um passe pendente continua registrado, e o log avisa.

---

## 4. Registro da execução e repetição do review

### Onde fica

O diretório padrão do review é:

```text
<git common dir>/tea-epic-waves/batch-review/<chave da execução>/<12 caracteres do commit base>/
```

Em um clone comum, o git common dir é `.git`. O diretório sobrevive a um reboot, não aparece no `git status`, e nenhuma execução o apaga. Ele contém:

| Arquivo | Conteúdo |
| --- | --- |
| `batch-review-report.md` | Relatório consolidado, com o comando de repetição. |
| `batch-review-run.json` | Registro da execução: commit base, stories, achados de integração abertos e estado do passe. |
| `round-N/` | Prompts, respostas, erros e `progress.json` de cada rodada. |

Um `batch_review_output_dir` explícito substitui o diretório padrão. Se ele guarda outra execução com o passe pendente, a nova grava em um subdiretório e avisa.

### Como repetir só o review

Com stories pendentes, o relatório tem a seção **Repetir o Review**.

1. Leia os achados no relatório.
2. Corrija o código e commite no branch alvo.
   Se o review parou porque um revisor alterou o repositório, leia a edição com `git status` e `git diff`. Descarte a edição ou commite, antes de repetir. O próximo review lê os arquivos como estão.
3. Confira que nenhuma execução está ativa no repositório. O comando avulso não usa o lock do workflow.
4. Execute o comando da seção. Ele já tem as stories pendentes, a base, o diretório e as opções.
5. Se o comando tem `[REDACTED]`, preencha o valor antes. A CLI recusa esse texto.
6. Quando não restar story pendente, execute o workflow de novo para fechar os épicos.

Sem o relatório, use a CLI com as stories em `review`:

```bash
/home/ubuntu/src/the_edge_agent/.venv/bin/python -m the_edge_agent.bmad_epic_waves_batch_review \
  --repo /caminho/absoluto/do/repo \
  --stories from-sprint-status \
  --fallback-harness claude \
  --defer-tests --test-command "make test"
```

A CLI procura o registro que contém essas stories. Se houver mais de um, ela pede `--output-dir` e `--base-head`.

**Sem um registro correspondente e sem `--base-head`, a CLI avisa, pula o passe de integração e pode promover as stories.** Passe em `--base-head` o commit anterior ao primeiro merge. Com essa base, o passe roda só se houver mais de um lote.

O código de saída é `0` com tudo aprovado, `1` com pendências e `2` com argumentos ou registro inválidos.

Se o review começa com arquivos não commitados, o relatório lista os caminhos em uma linha no início. Uma edição não commitada em um arquivo versionado interrompe o review antes do primeiro revisor. Um arquivo novo, fora do git, não interrompe.

O leitor procura achados no relatório inteiro, não só em `## Achados Verificados`. Um achado em formato desconhecido invalida a resposta, e o workflow chama o próximo provedor.

Um lote é reaproveitado quando a repetição usa o mesmo diretório, a mesma rodada e o mesmo `HEAD`, e só se todas as condições valem:

- todas as stories do lote estão `APPROVED`, sem achado `CRITICAL` ou `HIGH`;
- a rodada terminou sem mudança no repositório.

Um lote reprovado é revisado de novo. O passe de integração segue a mesma regra, e qualquer achado dele impede o reaproveitamento.

Estes arquivos de `round-N/` guardam respostas que nenhum review reaproveita:

| Arquivo | Motivo |
| --- | --- |
| `<lote>.rejected.md` | O repositório mudou durante a rodada. |
| `<lote>.interrupted.md` | O processo terminou antes de conferir o repositório. |
| `<lote>.unchecked.md` | A rodada ainda está ativa, ou foi interrompida. |

### Quando o passe é devido de novo

Um passe válido vale para o `HEAD` que ele leu e para as stories que ele cobriu. Na repetição, o passe roda de novo se:

- qualquer arquivo mudou depois desse `HEAD`, exceto o `sprint-status.yaml`; ou
- o histórico foi reescrito; ou
- o pedido inclui uma story que o passe não cobriu.

O autor e o assunto do commit não importam: um commit sem relação com os épicos também torna o passe devido.

### Herança de execuções pendentes

Uma nova execução herda cada registro com o passe pendente que tenha ao menos uma story em comum. O passe usa então a base mais antiga, todas as stories e os achados abertos. O log e o relatório listam as execuções herdadas.

O registro antigo não muda e continua pendente. Por isso, outra execução com as mesmas stories o herda de novo.

### Como limpar um registro velho ou corrompido

Um registro ilegível, ou com uma base que não serve mais, interrompe o review. Nada é revisado nem promovido. A mensagem dá o caminho do arquivo e termina com esta instrução:

```text
If a run named here is obsolete, delete its batch-review-run.json file and repeat the review. Its open findings are lost, and its stories can then be promoted without the integration pass.
```

1. Leia o arquivo e o relatório do mesmo diretório. Anote os achados que ainda valem.
2. Corrija no código os achados anotados e commite.
3. Apague só o `batch-review-run.json` citado. Não apague os outros diretórios.
4. Repita o review.

A remoção perde os achados de integração abertos daquele registro. Ela também perde a base, a lista de stories e a informação de que o passe era devido. A nova execução revê então só o próprio intervalo.

**Sem o registro, as stories podem passar para `done` sem o passe de integração.** Se as stories pendentes cabem em um só lote, o passe não roda. O novo review não conhece os achados que as seguravam. Por isso, faça a correção do passo 2 antes de repetir o review.

---

## 5. Fechamento dos épicos

Um épico está completo quando todas estas condições valem:

- todas as stories dele no `sprint-status.yaml` estão `done`, inclusive as de fora da execução;
- nenhuma story dele ficou sem integrar;
- a suíte completa está verde.

Com vários épicos, o review final também não pode ter sido interrompido. O resultado depende da quantidade de épicos:

| Execução | Documento | Quem grava `done` no épico |
| --- | --- | --- |
| Um épico | Uma retrospectiva do épico | O agente da retrospectiva |
| Vários épicos | **Uma** retrospectiva geral, com uma seção por épico e as pendências dos abertos | O código, só para os épicos completos |

Com vários épicos, o código confere antes se o documento está commitado, se é a retrospectiva desta execução e se nenhum status da execução mudou. Se algo falhar, nenhum épico fecha, e o resumo informa o motivo e o próximo `arg`.

Pontos de atenção:

- **Sem comando de teste, nenhum épico fecha.** O workflow procura um em `Makefile`, `pyproject.toml`, `package.json` e `Cargo.toml`. Se não achar, passe `test_command`.
- **`arg: "all"` pula épicos sem story candidata.** Para fechar um épico com todas as stories `done`, use uma lista explícita, como `"8,29"`.
- `run_retrospective: false` pula a retrospectiva e também o fechamento. `flip_epic_status: false` escreve o documento e mantém o status.
- `only_wave` nunca fecha épicos.

### Nunca grave `done` à mão para passar pelo review

Não mude uma story para `done` à mão para passar por um review interrompido ou incompleto. Uma interrupção impede o fechamento só na própria execução. A execução seguinte lê o `sprint-status.yaml`, vê todas as stories `done` e pode fechar o épico com o achado aberto. Corrija o achado e repita o review, como na seção 4.

Esta regra vale também quando o review termina sem interrupção, mas deixa stories pendentes.

Em `per_story` com `review_handoff: "manual"`, o veredito é seu. Conclua o seu review da story, ou use a CLI avulsa da seção 4 para revisá-la.

### Limites conhecidos

- **Uma nova execução desenvolve de novo uma story em `review`.** Ela trata como candidata toda story que não está `done`. Repita o review antes de iniciar outra execução.
- Código sem review entra no branch alvo durante a fase 1. Um defeito pode chegar a stories dependentes antes do review. Para épicos delicados, use `review_mode: "per_story"`.
- Dois merges limpos podem quebrar juntos. A suíte final detecta o problema, mas não aponta a story culpada.
- Se a causa da falha é geral, como um ambiente quebrado, continuar após a falha gasta mais modelo.
- Duas execuções do mesmo número de épico em repositórios diferentes compartilham os caminhos temporários e a sessão do tmux. Não as rode ao mesmo tempo.
- `only_wave: N` começa na onda N e roda também as seguintes. Para um subconjunto, use `story_keys`.

---

## 6. Referência de parâmetros

O cabeçalho do YAML lista todas as entradas. Esta tabela cobre o review e o agendamento.

| Parâmetro | Padrão | Descrição |
| --- | --- | --- |
| `review_mode` | `"batch_end"` | `"batch_end"` revisa no fim. `"per_story"` revisa dentro de cada worktree. |
| `defer_tests` | conforme `review_mode` | `true`: as stories não rodam a suíte completa. Nos dois casos, `test_command` roda no `HEAD` integrado antes do review final. |
| `max_review_cycles` | `3` em `per_story` | Ciclos de review por story. `0` desliga o review. Em `batch_end` explícito, é ignorado com aviso. |
| `review_handoff` | `manual` até 1 ciclo, `block` acima | `block` não integra a story sem aprovação. `manual` integra com status `review`. |
| `dot_max_parallel` | `4` | Stories ativas ao mesmo tempo. |
| `stop_on_wave_failure` | `false` | `true` impede o início de stories novas depois de uma falha. |
| `dev_harness` | `"agy"` | Desenvolvimento, correção e orquestração. Aceita `agy`, `claude`, `codex`, um wrapper como `claude-b`, ou `<família>:<binário>`. |
| `review_harness` | `"agy"` | Harness do review, com a mesma sintaxe. |
| `review_model` | `claude-opus-5-5-high` no `agy` | `claude-opus-5` no `claude`, `gpt-5.6-sol` no `codex`. |
| `review_fallback_harness` | nenhum | Provider usado só quando o primário falha. |
| `review_fallback_model` | padrão do harness | Modelo do fallback. |
| `batch_review_providers` | nenhum | Vários pools de review em paralelo, com fallback entre si. Exemplo: `["claude", "codex"]`. |
| `batch_review_max_stories` | `4` | Máximo de stories por lote. |
| `batch_review_max_parallel` | `4` | Lotes ao mesmo tempo por pool. |
| `batch_review_max_rounds` | `2` | `1` só revisa e relata. |
| `batch_review_auto_fix` | `true` com 2 rodadas ou mais | Liga o agente de correção. |
| `batch_review_integration_pass` | `true` | Liga o passe de integração. |
| `batch_review_fix_harness` | `dev_harness` | Harness do agente de correção. |
| `batch_review_fix_model` | `dev_model` | Modelo do agente de correção. |
| `batch_review_output_dir` | veja a seção 4 | Diretório do review. |
| `batch_review_timeout` | `1800` | Segundos por lote. |
| `batch_review_fix_timeout` | `3600` | Segundos para a correção. |
| `dev_timeout` | `7200` | Segundos para o agente de desenvolvimento de cada story. |
| `dev_idle_timeout` | `1800` | Segundos sem saída até encerrar esse agente. |
| `suite_timeout` | `1800` | Segundos para a suíte completa, no batch review e no fim do épico. |
| `batch_review_extra_rules` | vazio | Regras do repositório para os prompts de review e correção. |

### Limites de tempo e agentes `claude`

- `dev_idle_timeout` conta o tempo sem nenhum evento. Um comando longo e sem saída não gera evento. Use um valor maior que o comando mais longo que o agente roda, como a suíte.
- `dev_timeout` e `dev_idle_timeout` valem só para o agente de desenvolvimento. Os outros agentes da story têm limites fixos no YAML.
- Com um `dev_timeout` acima de 7200, o limite de cada nó do DOT cresce na mesma medida. O `dot_timeout` da execução inteira não muda.
- O workflow chama o `claude` com `--output-format stream-json --verbose`. Um wrapper informado em `*_harness_command` precisa repassar esses argumentos e a saída. Sem o evento final `result`, o agente conta como falha.
- Se a story termina com arquivos sem commit, o workflow devolve a story ao agente de finalização uma única vez, com a lista dos arquivos.

### Rotas de modelo por story

Com `auto_model: true`, o agente de grafo classifica cada story. Um risco pode elevar a rota. Rotas no `agy`:

| Rota | Desenvolvimento | Primeira correção em `per_story` |
| --- | --- | --- |
| `trivial` | `gemini-4-hydrogen-low` | `gemini-4-hydrogen-medium` |
| `small` | `gemini-4-hydrogen-medium` | `gemini-4-carbon-medium` |
| `standard` | `gemini-4-carbon-medium` | `gemini-4-neon-high` |
| `transversal` | `gemini-4-carbon-high` | `gemini-4-neon-xhigh` |
| `high_risk` | `gemini-4-neon-high` | `gemini-4-neon-xhigh` |
| `frontier` | `gemini-4-neon-xhigh` | `gemini-4-neon-xhigh` |

Sem classificação, com `deps` ou com `auto_model: false`, a story usa `dev_model`. O padrão no `agy` é `gemini-4-neon-xhigh`.

### Variações úteis

Acrescente estes campos à entrada:

| Objetivo | Campos |
| --- | --- |
| Só revisar e relatar | `"batch_review_max_rounds": 1` |
| Dois pools de review | `"batch_review_providers": ["claude", "codex"]` |
| Uma correção a mais | `"batch_review_max_rounds": 3` |
| Review por story | `"review_mode": "per_story"` |
| Tudo no Claude Code | `"dev_harness": "claude", "review_harness": "claude"` |
| Um só modelo de desenvolvimento | `"auto_model": false, "dev_model": "gemini-4-neon-xhigh"` |

---

## 7. Garantias fail-closed

| Situação | Comportamento |
| --- | --- |
| Um revisor altera o repositório | O review para e não promove nenhuma story. Nenhum relatório da rodada é reaproveitado. Arquivos que já estavam sujos não contam. |
| Resposta incompleta ou contraditória | Uma story omitida vira `MISSING`. Um `APPROVED` com achado `CRITICAL` ou `HIGH` vira `CHANGES_REQUESTED`. |
| Achado aberto que o workflow não consegue ler | A resposta é inválida, e o próximo provider roda. O relatório cita a linha e o arquivo da resposta. Notas e achados marcados como corrigidos não invalidam a resposta. |
| Tabela com mais achados que o texto | A resposta é inválida, porque um achado se perdeu. |
| `APPROVED` com achado `MEDIUM` | A story é promovida. O relatório lista o achado em "Achados que Não Bloquearam". |
| Todos os providers de um lote falham | As stories do lote ficam com `ERROR` e em `review`. |
| Passe de integração devido e sem resposta válida | O review para e não promove nenhuma story. |
| Registro ilegível ou base inutilizável | O review para antes de revisar. Veja a seção 4. |
| Story `BLOCKED` | Não é promovida, e os achados dela continuam no relatório. |
| Correção sem commit, com sobras, com histórico reescrito ou com mudança no `sprint-status.yaml` | O review para e não promove nenhuma story. |
| Suíte vermelha | Nenhuma story é promovida. |
| Outra execução no mesmo repositório | O `batch_review` do workflow roda com o lock do repositório. A CLI avulsa não o usa. |

---

## 8. Mapa de arquivos

- Workflow: `examples/workflows/bmad-epic-waves.yaml`
- Ciclo de cada story: `examples/workflows/bmad-story-cycle.yaml`
- Política de review: `python/src/the_edge_agent/bmad_epic_waves_policy.py`
- Batch review e CLI avulsa: `python/src/the_edge_agent/bmad_epic_waves_batch_review.py`
- Fechamento dos épicos: `python/src/the_edge_agent/bmad_epic_waves_closure.py`
- Skill: `examples/skills/bmad-epic-waves/SKILL.md`
- Migração do JavaScript: [bmad-epic-waves-js-migration.md](./bmad-epic-waves-js-migration.md)
- Fila de merge: [README-epic-waves-merge-queue.md](../../examples/workflows/README-epic-waves-merge-queue.md)
- Opções de DOT: [cli-reference.md](../shared/cli-reference.md)
