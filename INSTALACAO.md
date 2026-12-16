# Instalação

Este guia instala as três partes do sistema:

| Parte | Sistema | O que faz |
|---|---|---|
| Orquestrador | Ubuntu | Interface Web, banco de dados e distribuição das demandas |
| Worker de PA | Windows | Roda o Physical Analyzer (pelo script AutoHotkey) e gera o UFDR |
| Worker de IPED | Ubuntu com Nix | Roda o IPED sobre o UFDR ou sobre a imagem .E01, compacta os resultados num .7z com senha |

Os workers se conectam ao orquestrador pela porta TCP 12000 (WebSocket em
`/ws`). A interface Web usa a mesma porta.

## Antes de começar

**Pasta compartilhada.** As três máquinas precisam enxergar a mesma pasta,
com duas subpastas:

- `Demandas`: onde o perito coloca as evidências. Nas pastas indicadas no
  formulário e nas subpastas delas, cada `.ufdx` (extração do Cellebrite,
  processada pelo PA e pelo IPED) ou `.E01` (imagem, processada só pelo IPED)
  vira uma demanda. Cada pasta pode ter uma só evidência.
- `Processados`: onde os workers gravam os resultados, em
  `Processados/SP_<ano>_<número>/<o caminho da pasta da evidência em Demandas>`.

Este guia não trata de como montar essa pasta. Ele supõe que ela já está
acessível em cada máquina, por exemplo em `/mnt/shared` nas máquinas Linux e em
`\\servidor\Compartilhado` no Windows. Permissões necessárias:

| Máquina | Demandas | Processados |
|---|---|---|
| Orquestrador | leitura | leitura |
| Worker de PA | leitura | leitura e gravação |
| Worker de IPED | — | leitura e gravação |

**Versões.** O orquestrador e os workers precisam ser compilados a partir do
mesmo código: o orquestrador recusa um worker com outra versão do protocolo.
Ao atualizar, atualize todos juntos (ver [Atualização](#atualização)).

## 1. Compilação

O projeto usa o GHC 9.10. No Ubuntu, ele é compilado pelo Nix, com o
`flake.nix` do projeto; no Windows, pelo
[GHCup](https://www.haskell.org/ghcup/).

### No Ubuntu (orquestrador e worker de IPED)

As máquinas já têm o Nix (instalador da Determinate Systems, com flakes
habilitados). Cada executável é instalado num perfil do Nix próprio, fora da
pasta pessoal de qualquer usuário, para que o serviço não dependa de uma conta
de administrador. O perfil também protege o executável da coleta de lixo do Nix
(`nix-collect-garbage`) e guarda as versões anteriores. Na pasta do projeto:

```sh
# na máquina do orquestrador
sudo nix profile add --profile /nix/var/nix/profiles/orquestrador-forense .#orchestrator
# na máquina do worker de IPED
sudo nix profile add --profile /nix/var/nix/profiles/orquestrador-forense-worker .#worker
```

O Nix só enxerga os arquivos que o git acompanha: numa cópia do repositório com
arquivos novos, rode `git add` antes.

Os executáveis ficam em
`/nix/var/nix/profiles/orquestrador-forense/bin/orchestrator` e
`/nix/var/nix/profiles/orquestrador-forense-worker/bin/worker`, que são os
caminhos usados nos arquivos `.service`. Para voltar à versão anterior:
`sudo nix profile rollback --profile <perfil>` e reiniciar o serviço.

### No Windows (worker de PA)

Instale o GHCup pelas instruções do site (o instalador do Windows oferece o GHC
e o cabal) e fixe a versão: `ghcup install ghc 9.10.3 --set`. Na pasta do
projeto, num PowerShell:

```powershell
cabal update
cabal install exe:worker --installdir=C:\Users\PA\OrqFor --install-method=copy --overwrite-policy=always
```

O resultado é `C:\Users\PA\OrqFor\worker.exe`.

## 2. Orquestrador (Ubuntu)

**Usuário do serviço:**

```sh
sudo useradd --system --user-group --no-create-home --shell /usr/sbin/nologin orquestrador
```

Ele precisa ler a pasta compartilhada (ver a tabela de permissões acima).

**Configuração.** Crie `/etc/orquestrador-forense/orquestrador.json` a partir
de `orchestrator/orquestrador.exemplo.json`:

```json
{
  "banco": "/var/lib/orquestrador-forense/orquestrador.db",
  "pastaCompartilhada": "/mnt/shared"
}
```

- `banco`: o arquivo SQLite. Ele é criado na primeira execução.
- `pastaCompartilhada`: a raiz da pasta compartilhada, com `Demandas` e
  `Processados`. É nela que o orquestrador procura as evidências no envio do
  formulário. O campo é obrigatório, e o orquestrador não inicia se essas duas
  subpastas não existirem.

**Serviço.** Copie `orchestrator/linux/orquestrador-forense.service` e ajuste
`User`, `Group` e `RequiresMountsFor` (o ponto de montagem da pasta
compartilhada):

```sh
sudo cp orchestrator/linux/orquestrador-forense.service /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable --now orquestrador-forense
journalctl -u orquestrador-forense -f
```

O log deve mostrar `Escutando HTTP e WebSocket em 0.0.0.0:12000`. O systemd
cria `/var/lib/orquestrador-forense`, onde ficam o banco, as cópias de
segurança feitas antes de cada migração (`orquestrador.db.antes-v<N>`) e os
logs das demandas (`logs-demandas`). É essa pasta que precisa de backup.

**Firewall.** Libere a porta 12000 para os workers e para os computadores dos
peritos. Com o ufw, por exemplo:

```sh
sudo ufw allow from 10.0.0.0/24 to any port 12000 proto tcp
```

A interface Web fica em `http://<orquestrador>:12000/`.

## 3. Cadastro dos workers

O orquestrador só aceita workers cadastrados, e cada um com o tipo com que foi
cadastrado. Os comandos de cadastro precisam usar o mesmo banco do serviço:
rode-os como o usuário do serviço e com a mesma configuração. Fora do serviço,
o orquestrador não sabe das pastas que o systemd define e procuraria a
configuração na pasta do usuário.

```sh
o() { sudo -u orquestrador /nix/var/nix/profiles/orquestrador-forense/bin/orchestrator --config /etc/orquestrador-forense/orquestrador.json "$@"; }
o worker adicionar WIN-PA-01 --tipo pa
o worker adicionar LNX-IPED-01 --tipo iped
o worker listar
```

O id é o campo `workerId` do `worker.json` da máquina, e o tipo é o campo
`tipo`. Não é preciso parar o serviço. Para deixar de enviar demandas a um
worker sem apagá-lo: `o worker desativar <ID>` (e `o worker ativar <ID>` para
voltar). Um worker desativado ainda se conecta e entrega o que estiver
pendente.

## 4. Worker de IPED (Ubuntu com Nix)

**Usuário do serviço.** Ele precisa de uma pasta pessoal: o IPED do pacote Nix
roda a partir de uma cópia em `~/.local/share/iped/<versão>/` e lê os ajustes
de configuração de `~/.config/iped/` (ver o
[README do IPED-nix](https://github.com/VitorCBSB/IPED-nix)).

```sh
sudo useradd --create-home --user-group --shell /bin/bash iped
```

Ele precisa ler e gravar em `Processados` (ver a tabela de permissões acima).

**IPED.** Instale o pacote no perfil do usuário `iped`:

```sh
sudo -iu iped nix profile install github:VitorCBSB/IPED-nix
sudo -iu iped iped --help
```

A segunda linha cria a cópia de trabalho do IPED e confirma que ele roda. Os
ajustes de configuração e de perfis do IPED vão em `/home/iped/.config/iped/`,
e não na pasta pessoal de quem administra a máquina. O cache dos modelos do
Whisper, se ele estiver habilitado, também fica nessa pasta pessoal
(`/home/iped/.cache/huggingface`).

**7-Zip.** O worker usa o 7-Zip de linha de comando:

```sh
sudo apt install 7zip
command -v 7zz || command -v 7z
```

Use o caminho mostrado no campo `compactador` do `worker.json`.

**Configuração.** Crie `/etc/orquestrador-forense-worker/worker.json` a partir
de `worker/worker-iped.exemplo.json`:

```json
{
  "tipo": "iped",
  "orquestrador": "10.0.0.5",
  "workerId": "LNX-IPED-01",
  "iped": {
    "executavel": "/home/iped/.nix-profile/bin/iped",
    "argumentos": ["--nogui"]
  },
  "compactador": {
    "executavel": "/usr/bin/7zz",
    "argumentos": []
  },
  "pastaTrabalho": "/var/tmp/orquestrador-forense",
  "pastaCompartilhada": "/mnt/shared"
}
```

- `orquestrador`: endereço da máquina do orquestrador.
- `workerId`: o id cadastrado no orquestrador.
- `iped.executavel`: o caminho absoluto do `iped`. O serviço não tem o perfil
  do Nix no PATH, então o nome sozinho não basta. Confira com
  `sudo -iu iped command -v iped`.
- `iped.argumentos`: argumentos fixos. O worker acrescenta
  `-d <ufdr> -o <saída> --portable -log <log>` e, se o perfil escolhido no
  formulário não for o padrão, `-profile <perfil>`.
- `pastaTrabalho`: uma pasta num disco local da máquina, com caminho absoluto. O
  IPED grava a saída nela, e o 7-Zip cria o `.7z` nela. A pasta compartilhada
  só recebe os resultados prontos, no fim (etapa "Enviando os resultados"). Isso
  é muito mais rápido do que o IPED escrever pela rede. O usuário do serviço
  precisa poder gravar nela, e o disco precisa comportar a saída e o `.7z` das
  demandas que rodam ao mesmo tempo. Cada demanda usa uma subpasta, apagada
  depois do envio. Numa falha, a subpasta fica para diagnóstico: apague-a à mão
  quando não precisar mais dela.
- `pastaCompartilhada`: a raiz da pasta compartilhada nesta máquina.

**Serviço.** Copie `worker/linux/orquestrador-forense-worker.service` e ajuste
`User`, `Group` e `RequiresMountsFor`:

```sh
sudo cp worker/linux/orquestrador-forense-worker.service /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable --now orquestrador-forense-worker
journalctl -u orquestrador-forense-worker -f
```

O log deve mostrar que a configuração foi lida, que os programas executados
serão encerrados junto com o worker, e a conexão com o orquestrador. Os
resultados pendentes e os logs de cada demanda (`logs-execucao/demanda-<id>.log`
e o log do IPED, `demanda-<id>-iped.log`) ficam em
`/var/lib/orquestrador-forense-worker`.

## 5. Worker de PA (Windows)

**Pré-requisitos na máquina:**

- Physical Analyzer instalado, com a licença (dongle).
- O script AutoHotkey do Physical Analyzer numa pasta com o `run_ahk.bat` e o
  `config.ini`, por exemplo `C:\Users\PA\Desktop\PA_Auto`. O worker altera o
  `config.ini` a cada demanda (`File1`, `SaveTo`, `ReportSubDir`,
  `ExaminerName`). Se caminhos ou nomes puderem ter acentos, salve o
  `config.ini` em UTF-16 LE (no Bloco de Notas: Salvar como, Codificação
  "UTF-16 LE"): o AutoHotkey lê UTF-8 como ANSI e troca os acentos.
- A pasta compartilhada acessível pelo usuário que roda o worker.

**Sessão gráfica.** O script controla a tela, então o worker só aceita demandas
quando a sessão do usuário está ativa, desbloqueada e com a resolução e a
escala exigidas. Na prática:

- configure o logon automático do usuário (por exemplo com o Autologon do
  Sysinternals);
- desative o bloqueio de tela e a proteção de tela;
- não feche a área de trabalho remota pelo X: isso desconecta a sessão e o
  worker passa a ficar indisponível até que alguém volte a ela.

O painel de workers da interface Web mostra o motivo quando o worker está
indisponível.

**Configuração.** Crie `%LOCALAPPDATA%\OrquestradorForense\Worker\worker.json`
(por exemplo `C:\Users\PA\AppData\Local\OrquestradorForense\Worker\worker.json`)
a partir de `worker/worker.exemplo.json`:

```json
{
  "tipo": "pa",
  "orquestrador": "10.0.0.5",
  "workerId": "WIN-PA-01",
  "pa": {
    "executavel": "C:\\Users\\PA\\Desktop\\PA_Auto\\run_ahk.bat",
    "argumentos": []
  },
  "pastaTrabalho": "C:\\OrqFor\\trabalho",
  "pastaCompartilhada": "\\\\servidor\\Compartilhado",
  "resolucao": { "largura": 1920, "altura": 1080 },
  "escala": 100
}
```

- `pa.executavel`: o `.bat` do script. O `config.ini` precisa estar na mesma
  pasta.
- `pastaTrabalho`: uma pasta num disco local da máquina, com caminho absoluto.
  O Physical Analyzer grava o relatório (o UFDR) nela, e a pasta compartilhada
  só recebe o resultado pronto, no fim (etapa "Enviando os resultados"). Use um
  caminho curto: ele evita o limite de 260 caracteres do Windows durante o
  processamento. Cada demanda usa uma subpasta, apagada depois do envio; numa
  falha, ela fica para diagnóstico.
- `resolucao` e `escala`: as da calibração do script. São opcionais: sem elas,
  o worker não as confere.
- No JSON, cada `\` do Windows é escrito `\\`.

**Início automático.** O worker precisa rodar na sessão do usuário, e não como
serviço do Windows (serviços não têm área de trabalho). Uma tarefa agendada no
logon resolve. Num PowerShell como administrador:

```powershell
$acao = New-ScheduledTaskAction -Execute 'C:\Users\PA\OrqFor\worker.exe'
$gatilho = New-ScheduledTaskTrigger -AtLogOn -User 'PA'
$usuario = New-ScheduledTaskPrincipal -UserId 'PA' -LogonType Interactive
$opcoes = New-ScheduledTaskSettingsSet -ExecutionTimeLimit ([TimeSpan]::Zero) -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries
Register-ScheduledTask -TaskName 'Orquestrador Forense - worker' -Action $acao -Trigger $gatilho -Principal $usuario -Settings $opcoes
```

O `-ExecutionTimeLimit` zero impede que o Windows encerre o worker depois de 3
dias, que é o limite padrão das tarefas. A janela do worker mostra o log dele;
os logs de cada demanda ficam em
`%LOCALAPPDATA%\OrquestradorForense\Worker\logs-execucao`, junto com as
capturas de tela feitas quando o Physical Analyzer falha.

Para testar sem a tarefa, rode `C:\Users\PA\OrqFor\worker.exe` num terminal da
sessão do usuário. O log deve mostrar a configuração lida, a sessão gráfica
"Utilizável para automação" e a conexão com o orquestrador.

**Firewall.** O worker só abre conexões de saída (para a porta 12000 do
orquestrador); não é preciso liberar nada na entrada.

## Atualização

1. Espere os workers terminarem o que estão processando (o painel de workers
   mostra quais estão ocupados). Uma demanda interrompida fica com erro e
   precisa ser enviada de novo.
2. No Ubuntu, na pasta do projeto já atualizada, compile e instale as novas
   versões. O serviço que está rodando continua com a versão antiga até ser
   reiniciado.

   ```sh
   # na máquina do orquestrador
   sudo nix profile upgrade --profile /nix/var/nix/profiles/orquestrador-forense orchestrator
   # na máquina do worker de IPED
   sudo nix profile upgrade --profile /nix/var/nix/profiles/orquestrador-forense-worker worker
   ```

   O último argumento é o nome do pacote no perfil, mostrado por
   `nix profile list --profile <perfil>`.
3. Pare os workers e o orquestrador:
   `sudo systemctl stop orquestrador-forense-worker` no worker de IPED, encerrar
   o `worker.exe` no Windows, `sudo systemctl stop orquestrador-forense` no
   orquestrador.
4. No Windows, rode o `cabal install` da compilação (com o worker parado, porque
   o Windows não deixa substituir um executável em uso). Inicie o orquestrador
   (`sudo systemctl start orquestrador-forense`). Se a versão nova mudar o
   banco, ele faz a migração na inicialização, depois de copiar o banco para
   `orquestrador.db.antes-v<N>`.
5. Inicie os workers (`sudo systemctl start orquestrador-forense-worker` no
   worker de IPED; no Windows, a tarefa agendada ou um novo logon).

Um worker que ficou com resultados pendentes (por exemplo, desligado no meio de
uma entrega) os envia na próxima conexão.

## Onde ficam os arquivos

| | Configuração | Dados |
|---|---|---|
| Orquestrador | `/etc/orquestrador-forense/orquestrador.json` | `/var/lib/orquestrador-forense/` (banco, cópias de segurança, `logs-demandas/`) |
| Worker de IPED | `/etc/orquestrador-forense-worker/worker.json` | `/var/lib/orquestrador-forense-worker/` (`resultados-pendentes/`, `logs-execucao/`) |
| IPED (pacote Nix) | `/home/iped/.config/iped/` (ajustes) | `/home/iped/.local/share/iped/<versão>/` (cópia de trabalho) |
| Worker de PA | `%LOCALAPPDATA%\OrquestradorForense\Worker\worker.json` | `%LOCALAPPDATA%\OrquestradorForense\Worker\` (`resultados-pendentes\`, `logs-execucao\`) |

Dois workers na mesma máquina e com o mesmo usuário usariam as mesmas pastas de
dados e misturariam os resultados pendentes. Use um usuário para cada um.
