--verifica se uma disciplina pode ser cursada.

module Eligibility where

import Types
import Trajectory (estaCumprida, avaliarRegraMapa, regraEfetiva)
import qualified Data.Map as Map

foiCumprida :: DisciplinaID -> Trajetoria -> Bool
foiCumprida idDisc traj =
    maybe False estaCumprida (Map.lookup idDisc (estadoDisciplinas traj))

avaliarRegra :: Trajetoria -> RegraPreRequisito -> Bool
avaliarRegra traj = avaliarRegraMapa (estadoDisciplinas traj)

estaLiberada :: Disciplina -> Trajetoria -> Bool
estaLiberada disciplina traj =
    avaliarRegra traj (regraEfetiva traj disciplina)
semestreMinimoAtingido :: Disciplina -> Int -> Bool
semestreMinimoAtingido disciplina semSimulado =
    semSimulado >= max (semestre disciplina) (maybe 1 id (semestreMinimo disciplina))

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