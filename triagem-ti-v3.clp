; ===============================================
; Sistema Especialista: Triagem de Demandas de TI
; Versao v4 - Entrada por texto livre
; ===============================================

(defglobal
  ?*proximo-id* = 1
)

; --- Template principal do chamado ---
(deftemplate chamado
  (slot id)
  (slot descricao)         ; texto livre digitado pelo usuario
  (slot setor)             ; saude / educacao / adm / outro

  (slot origem (default portal))            ; portal / email / telefone
  (slot tipo-demanda (default desconhecido)); incidente / solicitacao / duvida
  (slot alvo (default desconhecido))        ; rede / sistema / impressora / computador / ponto / outro
  (slot tipo-usuario (default comum))       ; comum / gestor / atendimento-publico / critico
  (slot impacto (default desconhecido))     ; usuario / setor / organizacao
  (slot urgencia (default media))           ; baixa / media / alta

  (slot categoria (default desconhecida))
  (slot area-responsavel (default indefinida))
  (slot prioridade (default nao-definida))
  (slot sla-horas (default 0))
)

; --- Funcao helper para perguntar linha inteira ---
(deffunction perguntar-linha (?texto)
  (printout t crlf ?texto " ")
  (return (readline))
)

; --- Funcao principal: uma chamada = uma triagem ---
(deffunction nova-triagem ()
  (reset) ; limpa fatos antigos

  (printout t crlf "===== SISTEMA DE TRIAGEM DE DEMANDAS DE TI =====" crlf)
  (printout t "Digite a descricao da demanda (sem acento, em minusculo):" crlf)
  (bind ?desc (readline))

  (printout t crlf "Setor solicitante (saude / educacao / adm / outro): ")
  (bind ?setor (read))

  (bind ?id-atual ?*proximo-id*)
  (bind ?*proximo-id* (+ ?*proximo-id* 1))

  (assert
    (chamado
      (id ?id-atual)
      (descricao ?desc)
      (setor ?setor)))

  (run)
)

; =================================================
;  Regras de INTERPRETACAO da DESCRICAO
;  (decidem alvo, tipo-demanda, impacto, urgencia)
; =================================================

; --- Helper "contem" para checar se substring existe ---
(deffunction contem (?texto ?pedaco)
  (if (neq (str-index ?pedaco ?texto) FALSE)
  then TRUE
  else FALSE)
)

; ---------- ALVO / TIPO-DEMADA PELO TEXTO ----------

; Rede: palavras internet / rede / wifi
(defrule texto-rede
  ?c <- (chamado (descricao ?d) (alvo desconhecido))
  (test (or (contem ?d "internet")
            (contem ?d "rede")
            (contem ?d "wifi")
            (contem ?d "sem acesso")))
  =>
  (modify ?c (alvo rede) (tipo-demanda incidente))
)

; Sistema fora / erro / nao abre
(defrule texto-sistema-erro
  ?c <- (chamado (descricao ?d) (alvo desconhecido))
  (test (or (contem ?d "sistema")
            (contem ?d "errosistema")
            (contem ?d "nao abre sistema")
            (contem ?d "erro 500")
            (contem ?d "tela branca")))
  =>
  (modify ?c (alvo sistema) (tipo-demanda incidente))
)

; Impressora
(defrule texto-impressora
  ?c <- (chamado (descricao ?d) (alvo desconhecido))
  (test (or (contem ?d "impressora")
            (contem ?d "nao imprime")
            (contem ?d "imprimir boleto")
            (contem ?d "sem impressao")))
  =>
  (modify ?c (alvo impressora) (tipo-demanda incidente))
)

; Computador travando / lento / nao liga
(defrule texto-computador
  ?c <- (chamado (descricao ?d) (alvo desconhecido))
  (test (or (contem ?d "computador")
            (contem ?d "pc")
            (contem ?d "maquina")
            (contem ?d "travando")
            (contem ?d "nao liga")))
  =>
  (modify ?c (alvo computador) (tipo-demanda incidente))
)

; Ponto eletronico / relogio de ponto
(defrule texto-ponto
  ?c <- (chamado (descricao ?d) (alvo desconhecido))
  (test (or (contem ?d "ponto")
            (contem ?d "relogio")
            (contem ?d "batida")
            (contem ?d "relatorio de ponto")))
  =>
  (modify ?c (alvo ponto) (tipo-demanda incidente))
)

; Solicitacoes: criar usuario, liberar acesso, trocar senha etc
(defrule texto-solicitacao-acesso
  ?c <- (chamado (descricao ?d) (tipo-demanda desconhecido))
  (test (or (contem ?d "criar usuario")
            (contem ?d "usuario novo")
            (contem ?d "liberar acesso")
            (contem ?d "permissao")
            (contem ?d "trocar senha")))
  =>
  (modify ?c (tipo-demanda solicitacao))
)

; Se depois de tudo ainda nao definimos alvo: geral
(defrule texto-alvo-geral
  ?c <- (chamado (alvo desconhecido))
  =>
  (modify ?c (alvo outro))
)

; ---------- IMPACTO PELO TEXTO ----------

(defrule impacto-organizacao
  ?c <- (chamado (descricao ?d) (impacto desconhecido))
  (test (or (contem ?d "todos")
            (contem ?d "setores")
            (contem ?d "prefeitura inteira")
            (contem ?d "geral")
            (contem ?d "nenhum consegue")))
  =>
  (modify ?c (impacto organizacao))
)

(defrule impacto-setor
  ?c <- (chamado (descricao ?d) (impacto desconhecido))
  (test (or (contem ?d "setor")
            (contem ?d "unidade")
            (contem ?d "posto")
            (contem ?d "escola")
            (contem ?d "ubs")))
  =>
  (modify ?c (impacto setor))
)

; Default: impacto usuario
(defrule impacto-usuario-default
  ?c <- (chamado (impacto desconhecido))
  =>
  (modify ?c (impacto usuario))
)

; ---------- URGENCIA PELO TEXTO ----------

(defrule urgencia-alta-palavras
  ?c <- (chamado (descricao ?d) (urgencia media))
  (test (or (contem ?d "urgente")
            (contem ?d "parado")
            (contem ?d "sem funcionar")
            (contem ?d "precisa hoje")
            (contem ?d "nao consegue atender")))
  =>
  (modify ?c (urgencia alta))
)

(defrule urgencia-baixa-palavras
  ?c <- (chamado (descricao ?d) (urgencia media))
  (test (or (contem ?d "quando der")
            (contem ?d "assim que possivel")
            (contem ?d "sem pressa")
            (contem ?d "pode ser depois")))
  =>
  (modify ?c (urgencia baixa))
)

; =================================================
;  Regras de CATEGORIA / ÁREA (reutiliza alvo)
; =================================================

(defrule categoria-rede
  (declare (salience 50))
  ?c <- (chamado (alvo rede))
  =>
  (modify ?c (categoria rede) (area-responsavel equipe-redes))
)

(defrule categoria-sistema
  (declare (salience 50))
  ?c <- (chamado (alvo sistema))
  =>
  (modify ?c (categoria sistema) (area-responsavel equipe-sistemas))
)

(defrule categoria-impressora
  (declare (salience 50))
  ?c <- (chamado (alvo impressora))
  =>
  (modify ?c (categoria impressao) (area-responsavel suporte-local))
)

(defrule categoria-computador
  (declare (salience 50))
  ?c <- (chamado (alvo computador))
  =>
  (modify ?c (categoria hardware) (area-responsavel suporte-local))
)

(defrule categoria-ponto
  (declare (salience 50))
  ?c <- (chamado (alvo ponto))
  =>
  (modify ?c (categoria ponto-eletronico) (area-responsavel equipe-sistemas))
)

(defrule categoria-outro
  (declare (salience 40))
  ?c <- (chamado (alvo outro))
  =>
  (modify ?c (categoria geral) (area-responsavel service-desk))
)

; =================================================
;  Regras de PRIORIDADE (como antes)
; =================================================

(defrule prioridade-critica-org
  (declare (salience 40))
  ?c <- (chamado (tipo-demanda incidente) (impacto organizacao) (urgencia alta))
  =>
  (modify ?c (prioridade critica))
)

(defrule prioridade-critica-ponto
  (declare (salience 38))
  ?c <- (chamado (categoria ponto-eletronico) (impacto organizacao))
  =>
  (modify ?c (prioridade critica))
)

(defrule prioridade-alta-setor
  (declare (salience 35))
  ?c <- (chamado (impacto setor) (urgencia alta))
  =>
  (modify ?c (prioridade alta))
)

(defrule prioridade-alta-usuario-critico
  (declare (salience 33))
  ?c <- (chamado (tipo-usuario ?tu) (urgencia alta))
  (test (or (eq ?tu critico) (eq ?tu atendimento-publico)))
  =>
  (modify ?c (prioridade alta))
)

(defrule ajuste-solicitacao
  (declare (salience 32))
  ?c <- (chamado (tipo-demanda solicitacao) (prioridade critica))
  =>
  (modify ?c (prioridade alta))
)

(defrule prioridade-baixa
  (declare (salience 25))
  ?c <- (chamado (urgencia baixa) (prioridade nao-definida))
  =>
  (modify ?c (prioridade baixa))
)

(defrule prioridade-default
  (declare (salience 20))
  ?c <- (chamado (prioridade nao-definida))
  =>
  (modify ?c (prioridade media))
)

; =================================================
;  Regras de SLA (igual antes)
; =================================================

(defrule sla-critica
  (declare (salience 15))
  ?c <- (chamado (prioridade critica))
  =>
  (modify ?c (sla-horas 2))
)

(defrule sla-alta
  (declare (salience 14))
  ?c <- (chamado (prioridade alta))
  =>
  (modify ?c (sla-horas 8))
)

(defrule sla-media
  (declare (salience 13))
  ?c <- (chamado (prioridade media))
  =>
  (modify ?c (sla-horas 24))
)

(defrule sla-baixa
  (declare (salience 12))
  ?c <- (chamado (prioridade baixa))
  =>
  (modify ?c (sla-horas 72))
)

; =================================================
;  SAIDA / RELATORIO
; =================================================

(defrule exibir-resultado
  (declare (salience 0))
  (chamado
    (id ?id)
    (descricao ?desc)
    (setor ?setor)
    (origem ?origem)
    (tipo-demanda ?tipo)
    (alvo ?alvo)
    (tipo-usuario ?tusuario)
    (impacto ?impacto)
    (urgencia ?urgencia)
    (categoria ?cat)
    (area-responsavel ?area)
    (prioridade ?prio)
    (sla-horas ?sla))
  =>
  (printout t crlf "===== RESULTADO DA TRIAGEM =====" crlf)
  (printout t "Chamado ID: " ?id crlf)
  (printout t "Descricao: " ?desc crlf)
  (printout t "Setor: " ?setor crlf crlf)

  (printout t "Tipo de demanda: " ?tipo crlf)
  (printout t "Alvo: " ?alvo crlf)
  (printout t "Impacto: " ?impacto crlf)
  (printout t "Urgencia: " ?urgencia crlf crlf)

  (printout t "Categoria sugerida: " ?cat crlf)
  (printout t "Area responsavel: " ?area crlf)
  (printout t "Prioridade: " ?prio crlf)
  (printout t "SLA estimado (horas): " ?sla crlf crlf)

  (printout t "Recomendacao: encaminhar para " ?area
               " com prioridade " ?prio
               " e SLA de " ?sla " horas." crlf crlf)
)
