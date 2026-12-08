module Eligibility where

import Types
import Trajectory (estaCumprida, avaliarRegraMapa)
import qualified Data.Map as Map

foiCumprida :: DisciplinaID -> Trajetoria -> Bool
foiCumprida idDisc traj =
    maybe False estaCumprida (Map.lookup idDisc (estadoDisciplinas traj))

avaliarRegra :: Trajetoria -> RegraPreRequisito -> Bool
avaliarRegra traj = avaliarRegraMapa (estadoDisciplinas traj)

estaLiberada :: Disciplina -> Trajetoria -> Bool
estaLiberada disciplina traj =
    avaliarRegra traj (regraPreReq disciplina)

-- | Verifica se o estudante já atingiu o semestre mínimo exigido pelo PPC (ex.: 7º sem. para Projeto de TCC).
semestreMinimoAtingido :: Disciplina -> Int -> Bool
semestreMinimoAtingido disciplina semSimulado =
    case semestreMinimo disciplina of
        Nothing   -> True
        Just sMin -> semSimulado >= sMin

ofertaCompativel :: ConfiguracaoPlano -> Disciplina -> Int -> Bool
ofertaCompativel cfg disciplina semSimulado
    | not (considerarOferta cfg) = True
    | otherwise = case ofertaCadastrada disciplina of
        Nothing                     -> True
        Just OfertaTodoSemestre     -> True
        Just OfertaSemestresImpares -> odd semSimulado
        Just OfertaSemestresPares   -> even semSimulado
        Just (OfertaEspecifica xs)  -> semSimulado `elem` xs

statusAtual :: DisciplinaID -> Trajetoria -> EstadoDisciplina
statusAtual idDisc traj =
    Map.findWithDefault NaoInformada idDisc (estadoDisciplinas traj)

podeCursar :: ConfiguracaoPlano -> Disciplina -> Trajetoria -> Bool
podeCursar cfg disciplina traj =
    let st          = statusAtual (idDisciplina disciplina) traj
        jaCumprida  = estaCumprida st
        emCurso     = st == EmAndamento
        preReqsOk   = estaLiberada disciplina traj
        semMinOk    = semestreMinimoAtingido disciplina (semestreRef traj)
        ofertaOk    = ofertaCompativel cfg disciplina (semestreRef traj)
    in not jaCumprida && not emCurso && preReqsOk && semMinOk && ofertaOk

disciplinasElegiveis :: ConfiguracaoPlano -> [Disciplina] -> Trajetoria -> [Disciplina]
disciplinasElegiveis cfg matriz traj =
    filter (\d -> podeCursar cfg d traj) matriz