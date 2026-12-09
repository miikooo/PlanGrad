--interpreta os resultados do planejamento.

{-# LANGUAGE OverloadedStrings #-}

module Explanation where

import Types
import Eligibility (foiCumprida, ofertaCompativel)
import Trajectory (regraEfetiva)
import Planner (matrizCaminhoTCCPara, profundidadeDependentes, contarDependentes)
import Data.List (find, (\\))
import Data.Maybe (isNothing)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

analisarBloqueiosRegra :: Map DisciplinaID Disciplina -> Trajetoria -> RegraPreRequisito -> [MotivoBloqueio]
analisarBloqueiosRegra mapaDiscs traj regra = case regra of
    SemPreRequisito -> []
    Obrigatorio cid
        | foiCumprida cid traj -> []
        | otherwise -> [classificar cid]
    TodosDe rs -> concatMap (analisarBloqueiosRegra mapaDiscs traj) rs
    QualquerUmDe rs ->
        if any (null . analisarBloqueiosRegra mapaDiscs traj) rs
        then []
        else
            let nomesAlt = [ nome d | cid <- concatMap extrairIdsRegra rs, Just d <- [Map.lookup cid mapaDiscs] ]
            in [ReqAlternativoFaltante nomesAlt]
  where
    classificar reqId =
        let nomeReq = maybe (T.pack "Disciplina não catalogada") nome (Map.lookup reqId mapaDiscs)
            est     = Map.findWithDefault NaoInformada reqId (estadoDisciplinas traj)
        in case est of
            EmAndamento  -> ReqEmAndamento reqId nomeReq
            Reprovada    -> ReqReprovado reqId nomeReq
            NaoInformada -> ReqNaoInformado reqId nomeReq
            _            -> ReqPendente reqId nomeReq

formatarMotivo :: MotivoBloqueio -> Text
formatarMotivo motivo = case motivo of
    ReqPendente (DisciplinaID cod) nm ->
        cod <> " - " <> nm <> " (Pendente)"
    ReqEmAndamento (DisciplinaID cod) nm ->
        cod <> " - " <> nm <> " (Em andamento neste semestre)"
    ReqReprovado (DisciplinaID cod) nm ->
        cod <> " - " <> nm <> " (Reprovada: precisa cursar novamente)"
    ReqNaoInformado (DisciplinaID cod) nm ->
        cod <> " - " <> nm <> " (Não informada: esclareça se já concluiu)"
    ReqAlternativoFaltante nomes ->
        "Necessário cumprir ao menos uma entre: " <> T.intercalate " ou " nomes
    NaoOfertadaNoSemestre semDisc semAtual ->
        T.pack ("Oferta incompatível com o " ++ show semAtual ++ "º semestre (referência PPC: " ++ show semDisc ++ "º).")
    SemestreMinimoNaoAtingido semAtual semMin ->
        T.pack ("Planejamento a partir do " ++ show semMin ++ "º semestre (simulação atual no " ++ show semAtual ++ "º sem.)")

diagnosticarMatriz :: ConfiguracaoPlano -> PPC -> Trajetoria -> [SemestrePlanejado] -> [ExplicacaoDisciplina]
diagnosticarMatriz cfg ppc traj semsPlanejados =
    let matriz    = disciplinas ppc
        mapaDiscs = Map.fromList [ (idDisciplina d, d) | d <- matriz ]
        subTCC    = matrizCaminhoTCCPara ppc traj
        setTCC    = Set.fromList (map idDisciplina subTCC)

        semestreAlocado cid =
            find (\sp -> any (\d -> idDisciplina d == cid) (spDisciplinas sp)) semsPlanejados

        diagnosticar d =
            let cid = idDisciplina d
                est = Map.findWithDefault NaoInformada cid (estadoDisciplinas traj)
                bloqSem = [ SemestreMinimoNaoAtingido (semestreRef traj) sMin
                          | let sMin = max (semestre d) (maybe 1 id (semestreMinimo d)), semestreRef traj < sMin ]
                bloqReq = analisarBloqueiosRegra mapaDiscs traj (regraEfetiva traj d)
                bloqOfe = [ NaoOfertadaNoSemestre (semestre d) (semestreRef traj)
                          | not (ofertaCompativel cfg d (semestreRef traj)) ]
                bloqs   = bloqSem ++ bloqOfe ++ bloqReq
                prof    = profundidadeDependentes subTCC cid
                desb    = contarDependentes subTCC cid

                (stPlan, resumo) = case est of
                    ConcluidaConfirmada ->
                        (JaCumpridaConfirmada, "Concluída e confirmada pelo estudante.")
                    ConcluidaPorSuposicao ->
                        (JaCumpridaSuposicao, "Considerada concluída por suposição (progressão ideal). Clique para corrigir se necessário.")
                    Dispensada ->
                        (JaDispensada, "Disciplina dispensada/aproveitada.")
                    EmAndamento ->
                        (CursandoAtualmente, "Em andamento no semestre atual; liberará dependentes no próximo semestre.")
                    _ | not (null bloqs) ->
                        (Bloqueada bloqs, "Bloqueada: " <> T.intercalate "; " (map formatarMotivo bloqs))
                      | objetivoAlvo cfg == ChegarAoTCC && not (cid `Set.member` setTCC) ->
                        (ForaDoEscopoTCC, "Não é pré-requisito direto ou indireto do TCC (escopo focado na rota do TCC).")
                      | otherwise ->
                        case semestreAlocado cid of
                            Just sp ->
                                let justif = if spNumero sp == semestreRef traj
                                             then T.pack ("Incluída no " ++ show (spNumero sp) ++ "º sem. (desbloqueia " ++ show desb ++ " disciplina(s), cadeia de profundidade " ++ show prof ++ ").")
                                             else T.pack ("Planejada para o " ++ show (spNumero sp) ++ "º sem.")
                                in (SugeridaNoSemestre (spNumero sp) justif, justif)
                            Nothing ->
                                ( AdiadaPorCargaHoraria (cargaHoraria d)
                                , T.pack ("Elegível, mas adiada por ultrapassar o limite de " ++ show (limiteCarga cfg) ++ "h do semestre.")
                                )
            in ExplicacaoDisciplina d stPlan resumo
    in map diagnosticar matriz

gerarAvisosIncerteza :: PPC -> ConfiguracaoPlano -> Trajetoria -> [Text]
gerarAvisosIncerteza ppc cfg traj =
    let subTCC = matrizCaminhoTCCPara ppc traj
        qtdSupostas = length
            [ d | d <- subTCC
            , Map.lookup (idDisciplina d) (estadoDisciplinas traj) == Just ConcluidaPorSuposicao
            ]
        qtdNaoInf = length
            [ d | d <- subTCC
            , Map.lookup (idDisciplina d) (estadoDisciplinas traj) == Just NaoInformada
            ]
        semDadosOferta = all (isNothing . ofertaCadastrada) (disciplinas ppc)
    in concat
        [ [ T.pack ("Simulação baseada em progressão ideal: " ++ show qtdSupostas ++ " disciplina(s) anterior(es) da rota do TCC estão marcadas como concluídas por suposição.")
          | qtdSupostas > 0
          ]
        , [ T.pack ("Atenção: " ++ show qtdNaoInf ++ " disciplina(s) na cadeia do TCC está(ão) como 'Não Informada' e não libera(m) pré-requisitos.")
          | qtdNaoInf > 0
          ]
        , [ T.pack "O plano considera as quebras de pré-requisito selecionadas como hipóteses de autorização, sem dar aprovação nas matérias pendentes." | not (Map.null (quebrasRequisitos traj)) ]
        , [ T.pack "A rota não restringe todas as ofertas por período letivo."
          | semDadosOferta || not (considerarOferta cfg)
          ]
        , [ T.pack "Oferta regular estimada; confirme as turmas no calendário acadêmico." | considerarOferta cfg ]
        ]
compararRotas :: [Disciplina] -> Maybe RotaCompleta -> RotaCompleta -> [DisciplinaID] -> Maybe DiffRota
compararRotas _ Nothing _ _ = Nothing
compararRotas matriz (Just ant) nova quebradasIds =
    let mapaNomes = Map.fromList [ (idDisciplina d, nome d) | d <- matriz ]
        nomeDe cid = Map.findWithDefault (let DisciplinaID c = cid in c) cid mapaNomes
        sAnt = rotaSemestreConclusaoTCC ant
        sNov = rotaSemestreConclusaoTCC nova
        delta = case (sAnt, sNov) of
            (Just a, Just b) -> b - a
            _                -> 0
        baseAnt = case rotaSemestres ant of
            (s:_) -> map nome (spDisciplinas s)
            []    -> []
        baseNov = case rotaSemestres nova of
            (s:_) -> map nome (spDisciplinas s)
            []    -> []
        entraram = baseNov \\ baseAnt
        sairam   = baseAnt \\ baseNov
        quebradasNomes = map nomeDe quebradasIds
        resumo = case (sAnt, sNov) of
            (Just a, Just b)
                | b > a -> T.pack ("Previsão de conclusão do TCC alterada do " ++ show a ++ "º para o " ++ show b ++ "º semestre (+" ++ show (b - a) ++ " sem.).")
                | b < a -> T.pack ("Previsão de conclusão do TCC antecipada do " ++ show a ++ "º para o " ++ show b ++ "º semestre (" ++ show (b - a) ++ " sem.).")
                | otherwise -> T.pack ("Previsão de conclusão do TCC mantida no " ++ show b ++ "º semestre, com reorganização interna.")
            _ -> T.pack "Trajetória recalculada com base nas alterações informadas."
    in Just DiffRota
        { diffSemestresDelta      = delta
        , diffResumo              = resumo
        , diffSuposicoesQuebradas = quebradasNomes
        , diffEntraramProximoSem  = entraram
        , diffSairamProximoSem    = sairam
        }