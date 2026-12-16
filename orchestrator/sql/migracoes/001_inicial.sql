CREATE TABLE estados_processamento (
    id        INTEGER PRIMARY KEY,
    codigo    TEXT NOT NULL UNIQUE,
    descricao TEXT NOT NULL
);

CREATE TABLE usuarios (
    email         TEXT PRIMARY KEY,
    nome          TEXT NOT NULL,
    matricula     TEXT NOT NULL,
    criado_em     TEXT NOT NULL,
    ultimo_acesso TEXT NOT NULL
);

CREATE TABLE workers (
    id               TEXT PRIMARY KEY,
    tipo             TEXT NOT NULL CHECK (tipo IN ('pa', 'iped')),
    ip_address       TEXT,
    ativa            INTEGER NOT NULL DEFAULT 1,
    ultimo_heartbeat TEXT
);

-- Em demandas: worker_id é o worker que está com a demanda agora (vazio quando
-- ela está numa fila); worker_pa e worker_iped registram quem fez cada etapa.
-- evidencia é o arquivo a processar (Demandas/.../<nome>.ufdx ou .E01).
-- entrada_iped é o que o IPED processa: o UFDR gerado pelo PA, ou a própria
-- imagem .E01, que entra direto na fila do IPED (sem worker_pa). Enquanto
-- estiver vazio, a extração .ufdx ainda não passou pelo PA.
-- refazer_de é a demanda com erro que esta refaz ("Tentar novamente"). Cada
-- demanda é refeita no máximo uma vez (índice único).

CREATE TABLE demandas (
    id                 INTEGER PRIMARY KEY AUTOINCREMENT,
    usuario_email      TEXT NOT NULL REFERENCES usuarios(email),
    worker_id          TEXT REFERENCES workers(id),
    worker_pa          TEXT REFERENCES workers(id),
    worker_iped        TEXT REFERENCES workers(id),
    estado_id          INTEGER NOT NULL REFERENCES estados_processamento(id),
    config_json        TEXT NOT NULL,
    urgente            INTEGER NOT NULL DEFAULT 0,
    sp_numero          INTEGER NOT NULL,
    sp_ano             INTEGER NOT NULL,
    evidencia          TEXT NOT NULL,
    entrada_iped       TEXT,
    caminho_saida      TEXT,
    mensagem_erro      TEXT,
    submetida_em       TEXT NOT NULL,
    iniciada_em        TEXT,
    concluida_em       TEXT,
    logs_recebidos_em  TEXT,
    refazer_de         INTEGER REFERENCES demandas(id)
);

CREATE UNIQUE INDEX demandas_refazer_de ON demandas(refazer_de) WHERE refazer_de IS NOT NULL;

INSERT INTO estados_processamento (id, codigo, descricao) VALUES
    (1, 'NA_FILA_PA',      'Na fila do PA (aguardando máquina)'),
    (2, 'INICIALIZANDO',   'Inicializando ambiente'),
    (3, 'EXECUTANDO_PA',   'Executando PA'),
    (4, 'EXECUTANDO_IPED', 'Executando IPED'),
    (5, 'FINALIZADO',      'Concluído com sucesso'),
    (6, 'ERRO',            'Falha no processamento'),
    (7, 'CANCELADO',       'Cancelado pelo usuário'),
    (8, 'COMPACTANDO',     'Compactando os resultados'),
    (9, 'CALCULANDO_HASH', 'Calculando o hash do arquivo compactado'),
    (10, 'NA_FILA_IPED',   'Na fila do IPED (aguardando máquina)'),
    (11, 'ENVIANDO_RESULTADOS', 'Enviando os resultados para a pasta compartilhada');
