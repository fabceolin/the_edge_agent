# Epic waves: um motor e uma skill para todos os harnesses

Data: 2026-12-30. Estado: revisado contra o código, aguardando aprovação.

## Intenção

Hoje o mesmo nome, `bmad-epic-waves`, executa coisas diferentes conforme o harness:

| Harness | O que executa hoje |
|---|---|
| Claude Code | `~/.claude/workflows/bmad-epic-waves.js` |
| `agy` | YAML do `tea`, via symlink para `examples/skills/bmad-epic-waves` |
| `codex` | YAML do `tea`, via cópia desatualizada da skill |
| `pi` | Nada |

O objetivo é ter um motor (o YAML do `tea`) e uma skill, sem cópias. O JS é aposentado.

Este trabalho também prepara uma etapa futura: uma skill que gera e executa um grafo para qualquer
atividade multiagente. Por isso, o escalonamento muda no `tea run --from-dot`, e não no código do BMad.

## Objetivos

1. `claude`, `codex`, `agy` e `pi` chamam a mesma skill, no mesmo arquivo.
2. Um nó inicia quando as dependências dele terminam, sem esperar a onda.
3. O review no fim do épico é o comportamento padrão.
4. Um passe de integração procura defeitos entre stories de lotes diferentes.
5. Uma falha bloqueia só o que depende dela.
6. Uma execução com vários épicos termina com uma retrospectiva geral e fecha os épicos completos.
7. O JS sai do repo `bmad-epic-waves` sem perda de paralelismo.

## Fora do escopo

- O planejador genérico, que transforma um objetivo em grafo.
- `pi` como executor de stories (`dev_harness: "pi"`). Aqui o `pi` só **chama** a skill.
- Equivalentes de `autoAccept`, `storyOverrides` e `targetBranch`. A migração os documenta como removidos.
  O YAML usa sempre o branch atual do repo.
- Uma retrospectiva separada para cada épico em execuções com vários épicos.
- Retomar, na mesma execução, as stories bloqueadas por uma falha que o `escalate_failed` depois resolveu.
  Elas rodam na próxima execução.
- Suíte completa após cada merge.
- Mudança do harness padrão de desenvolvimento, que continua `agy`.
- A divergência atual de `only_wave`: a documentação diz "só a onda N", mas o YAML também usa
  `--dot-start-wave N`. Este trabalho não muda esse comportamento.

## O que seria um fracasso

- Uma segunda story mergeia ao mesmo tempo que outra no repo principal.
- Uma story inicia antes do merge de uma dependência.
- Uma story com defeito de integração é promovida para `done`.
- Uma nova cópia da skill aparece em um diretório de harness.

## Abordagens consideradas

| Abordagem | Ganho | Custo |
|---|---|---|
| Remover o JS já | Entrega rápida | Perde o início por dependência que o JS tem |
| **Corrigir o `--from-dot`, depois remover o JS** | Sem perda; serve a qualquer DAG | Muda o runner de DOT |
| Escalonador próprio do epic-waves | Não toca no CLI | Cria um segundo motor |

Escolhida pelo Fabrício: a segunda.

## PR 1: `the_edge_agent`

### 1. Escalonamento por dependência

O `--from-dot` tem duas barreiras hoje: espera a onda inteira e, dentro dela, espera cada lote de
`--dot-max-parallel` nós.

Nova opção: `--dot-schedule waves|ready`.

- `waves` é o padrão e mantém o comportamento atual. DOTs existentes não mudam.
- `ready` inicia um nó quando há vaga e todos os predecessores terminaram com sucesso.
- `bmad-epic-waves.yaml` passa `--dot-schedule ready`.
- `bmad-epic-waves.yaml` muda o padrão de `stop_on_wave_failure` para `false`, que já usa
  `--dot-dependency-safe-continue`. Com `true`, uma falha impede o início de qualquer nó novo. O padrão do
  `tea run --from-dot` não muda.

Regras do modo `ready`:

- Nunca há mais de `--dot-max-parallel` nós ativos.
- Com mais nós prontos do que vagas, vale a ordem do plano: onda e depois passo.
- **Falha com `--dot-stop-on-failure`:** nenhum nó novo inicia. Os nós ativos terminam. O resumo lista
  os nós não iniciados. Isto difere de `waves`, que ainda executa os lotes restantes da onda atual.
- **Falha com `--dot-dependency-safe-continue`:** só os descendentes da falha são bloqueados.
- **Falha com `--no-dot-stop-on-failure`:** mantém a continuação legada. Um predecessor que falhou conta
  como terminado.
- `--dot-start-wave`, `--dot-start-step` e `--dot-start-from` mantêm o significado. Os nós pulados
  contam como `resume-skipped`.
- O dry-run continua mostrando as ondas e informa o modo de escalonamento.
- As linhas `Completed:`, `Failed:`, `Dependency-blocked:` e `Nodes: N/M succeeded` não mudam. O nó
  `run_waves` faz o parse delas.
- Timeout por nó, arquivo de exit code e nomes de janela do tmux não mudam.

O comando de cada story continua `prepare && story-cycle && merge`. O nó só termina após o merge,
portanto a dependência garante que o código anterior já está no branch. Isso só vale com
`integrate_in_flight=true`, que é o padrão. Com `false`, o YAML usa `--dot-schedule waves` e o log informa
o motivo. A fila de merge por `flock` não muda. A verificação do épico e a retrospectiva continuam depois de todas as stories.

### 2. Review no fim como padrão

| Entrada do usuário | `review_mode` | `defer_tests` |
|---|---|---|
| Nada | `batch_end` | `true` |
| `max_review_cycles` ou `review_handoff`, sem `review_mode` | `per_story` | `false` |
| `review_mode` explícito | O valor informado | `true` em `batch_end`, `false` em `per_story` |
| `defer_tests` explícito | Conforme as linhas acima | O valor informado |

O log informa o modo escolhido e o motivo. Se `batch_end` for explícito e vier com
`max_review_cycles` ou `review_handoff`, o log avisa que esses campos são ignorados.

### 3. Passe de integração

- Roda no `batch_review` quando a primeira rodada tem mais de um lote.
- É mais um revisor read-only, em paralelo com os lotes, com os mesmos providers e fallback.
- Recebe o intervalo `run_base_head..HEAD` e a lista de todas as stories da execução. O prompt instrui o
  revisor a ler o diff com git; o diff não vai no prompt.
- Procura só defeitos **entre** stories: contratos, schemas, migrations, rotas, configuração e lógica
  duplicada. Os lotes continuam responsáveis pelos ACs.
- Cada achado cita ao menos uma story da execução. Um achado `CRITICAL`, `HIGH` ou `MEDIUM` muda para
  `CHANGES_REQUESTED` toda story citada, mesmo que o lote a tenha aprovado. `BLOCKED` prevalece.
- Os achados entram no ciclo existente de correção, suíte e novo review.
- Após um commit de correção, o passe roda de novo na rodada seguinte.
- Se o passe falhar em todos os providers, ou não houver `run_base_head`, nenhuma story é promovida e o
  relatório informa a causa.
- `batch_review_integration_pass` (padrão `true`) desliga o passe.
- A execução grava em `batch_review_output_dir` a base, a lista completa de stories e os achados de
  integração abertos. O relatório imprime o comando exato para repetir o review.
- Na CLI própria, o passe usa esses dados e roda sempre que houver achado de integração aberto, mesmo com
  um só lote. Sem dados e sem `--base-head`, a CLI funciona como hoje e avisa que o passe não rodou.
- O diretório padrão desses dados não pode ser apagado pela execução seguinte.
- O relatório consolidado tem uma seção própria para o passe.

### 4. Retrospectiva geral

Hoje o YAML pula a retrospectiva e o fechamento quando há vários épicos. O novo comportamento é um passo
único no fim, como no review:

- `verify_epic` calcula em código quais épicos fecharam. Um épico fecha quando todas as stories dele no
  `sprint-status.yaml` estão `done`, nenhuma ficou sem integrar e a suíte está verde. A contagem inclui
  stories fora desta execução.
- Se ao menos um épico fechou, `retro_run` escreve **um** documento sobre a execução inteira. Ele inclui
  uma seção curta por épico e as pendências dos épicos que não fecharam.
- Só os épicos da lista calculada passam para `done`. A chave `epic-N-retrospective` de cada um aponta
  para o documento geral.
- Um épico que já está `done` com retrospectiva não é alterado.
- `run_retrospective`, `flip_epic_status`, `only_wave` e `dry_run` mantêm o significado.
- Com um só épico, o resultado é o mesmo de hoje.

### 5. Skill única

A fonte é `examples/skills/bmad-epic-waves/`. O texto deve servir aos quatro harnesses:

- O harness que **chama** a skill não define o harness que **executa** as stories. O padrão é `agy`.
- O exemplo de execução aprovada usa o novo padrão, sem `max_review_cycles`.
- A checagem de processos ativos cobre `tea run`, `claude`, `codex`, `agy` e `pi`.
- Uma seção mostra a instalação por symlink e avisa para não copiar.

### 6. Documentação

Atualizar a referência da CLI, o guia de batch review, o cabeçalho do YAML e o guia de DOT. Criar uma
tabela de migração dos argumentos do JS para o YAML, com os removidos.

### Testes

- O nó C, dependente só de A, inicia enquanto B ainda roda.
- O quinto nó independente inicia quando a primeira de quatro vagas é liberada.
- O limite de paralelismo e a ordem de dependência valem para DAGs gerados (teste de propriedade).
- Os três modos de falha e as opções de retomada funcionam em `ready`.
- Os testes atuais de `waves` passam sem alteração.
- Cada linha da tabela de padrões de review tem um teste.
- O passe de integração cobre: um lote, vários lotes, achado sobre story aprovada, falha do revisor e
  nova rodada após correção.

- Uma falha bloqueia só os descendentes por padrão, e `stop_on_wave_failure: true` restaura a parada geral.
- A retrospectiva geral cobre: todos os épicos fecham, só um fecha, nenhum fecha, suíte vermelha, épico com
  story pendente fora da execução e um só épico.

Os testes do escalonador não dependem de esperas longas. A lógica de decisão fica em uma função
separada do tmux.

## PR 2: `bmad-epic-waves`

- Remover o JS e os testes dele. O histórico do git preserva o código.
- O README aponta para o `tea`, a skill e a tabela de migração.
- O merge só ocorre depois do merge da PR 1 e de uma execução real, com um épico, a partir do Claude Code.

Esse repo é o próprio `~/.claude/workflows`. O checkout do branch da PR 2 remove o JS localmente e
permite testar a skill no Claude Code sem dois itens de mesmo nome.

## Instalação local, fora das PRs

```
examples/skills/bmad-epic-waves          (única cópia real)
  ├─ ~/.agents/skills/bmad-epic-waves                   symlink; lido por codex e pi
  ├─ ~/.claude/skills/bmad-epic-waves                   symlink
  └─ ~/.gemini/antigravity-cli/skills/bmad-epic-waves   symlink; já existe
```

A pasta `~/.codex/skills/bmad-epic-waves` sai do caminho, com backup, para o `codex` não ver a skill duas
vezes. A leitura de `~/.agents/skills` está confirmada na documentação do `pi` 1.10.0. No `codex` 0.180.0
ela ainda precisa ser testada. Se falhar, `~/.codex/skills/bmad-epic-waves` vira symlink.

## Trade-offs aceitos

- Continuar após uma falha gasta mais modelo quando a causa é geral, como um ambiente quebrado.
- Código sem review entra no branch alvo durante as ondas. Um defeito pode chegar a stories dependentes
  antes do review. `per_story` continua disponível para épicos delicados.
- Dois merges limpos podem quebrar juntos. A suíte final detecta isso, mas não aponta o culpado.
- Uma nova execução trata uma story em `review` como candidata e a desenvolve de novo. Com `batch_end`
  como padrão, isso fica mais provável. A documentação orienta usar a CLI própria do batch review
  (`python -m the_edge_agent.bmad_epic_waves_batch_review`) para repetir só o review.
- O Claude Code perde o acompanhamento por `/workflows` e a retomada por cache. O tmux, os recibos e as
  worktrees preservadas ocupam esse lugar.

## Decisões deixadas para quem implementa

- Nomes de funções, estrutura interna do escalonador e formato exato do relatório.
- Os textos dos prompts do passe de integração e da retrospectiva geral.
