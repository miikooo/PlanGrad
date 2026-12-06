{-# LANGUAGE OverloadedStrings #-}

module Main where

import Types
import Curriculum (carregarRepositorioPPCs)
import Graphs (validarPPC)
import Trajectory (inicializarProgressaoIdeal, atualizarSituacao)
import Planner (simularTrajetoria, calcularMarcosTCC)
import qualified Data.Map as Map

assertBool :: String -> Bool -> IO ()
assertBool nomeTeste cond =
    if cond
        then putStrLn $ "[PASS] " ++ nomeTeste
        else ioError (userError $ "[FAIL] " ++ nomeTeste)

main :: IO ()
main = do
    putStrLn "=== Executando Testes Automatizados do PlanGrad ==="

    -- 1. Currículo vazio deve falhar na validação
    let ppcVazio = PPC (PPCID "V") "Inst" "Curso" "1" "2026" "Teste" Nothing HorasAula [] []
    assertBool "Rejeita currículo vazio" (validarPPC ppcVazio == Left CurriculoVazio)

    -- 2. Ciclo de dependências deve falhar
    let dA = Disciplina (DisciplinaID "A") "Mat A" 1 60 (Obrigatorio (DisciplinaID "B")) Nothing
    let dB = Disciplina (DisciplinaID "B") "Mat B" 2 60 (Obrigatorio (DisciplinaID "A")) Nothing
    let ppcCiclo = ppcVazio { etapasTCC = [DisciplinaID "B"], disciplinas = [dA, dB] }
    assertBool "Detecta ciclo de dependências" (validarPPC ppcCiclo == Left CicloDetectado)

    -- 3. Carregamento e validação do PPC oficial
    ppcs <- carregarRepositorioPPCs
    ppc <- case ppcs of
        []    -> ioError (userError "[FAIL] Nenhum PPC oficial carregado")
        (p:_) -> do
            assertBool "Carrega PPC oficial do repositório" True
            pure p

    assertBool "PPC oficial passa na validação estrutural" (validarPPC ppc == Right ())

    -- 4. Progressão ideal no 5º semestre
    let traj5 = inicializarProgressaoIdeal ppc 5
    assertBool "Pré-Cálculo (1º sem) inicia como ConcluidaPorSuposicao"
        (Map.lookup (DisciplinaID "CCB0907") (estadoDisciplinas traj5) == Just ConcluidaPorSuposicao)
    assertBool "Cálculo III (5º sem) inicia como Pendente"
        (Map.lookup (DisciplinaID "CCB0931") (estadoDisciplinas traj5) == Just Pendente)

    -- 5. Marcos do TCC na progressão ideal do 5º semestre (adiantamento até 400h)
    let cfg400 = ConfiguracaoPlano 400 False ChegarAoTCC
    let (mDesb400, mTCC400, mCurso400) = calcularMarcosTCC cfg400 ppc traj5
    assertBool "Desbloqueia Projeto de TCC para o 6º semestre" (mDesb400 == Just 6)
    assertBool "Conclui TCC no 7º semestre (etapas separadas)" (mTCC400 == Just 7)
    assertBool "Com adiantamento até 400h, curso completo não termina antes do TCC" (mCurso400 >= mTCC400)

    -- 6. Marcos com carga padrão de 360h/semestre (distinção clara entre TCC e curso completo)
    let cfg360 = ConfiguracaoPlano 360 False ChegarAoTCC
    let (_, mTCC360, mCurso360) = calcularMarcosTCC cfg360 ppc traj5
    assertBool "Com carga padrão de 360h, TCC conclui no 7º sem. e curso completo termina depois"
        (mTCC360 == Just 7 && mCurso360 > mTCC360)

    -- 7. Cenário-chave: marcar Pré-Cálculo (1º sem) como Pendente no 5º semestre
    case atualizarSituacao (disciplinas ppc) (DisciplinaID "CCB0907") Pendente traj5 of
        Left err -> ioError (userError err)
        Right (trajAlterada, quebradas) -> do
            assertBool "Invalida Cálculo I e Cálculo II em cascata"
                (DisciplinaID "CCB0917" `elem` quebradas && DisciplinaID "CCB0925" `elem` quebradas)
            let (_, mTCC2, _) = calcularMarcosTCC cfg400 ppc trajAlterada
            assertBool "Previsão de conclusão do TCC recua do 7º para o 10º semestre"
                (mTCC2 == Just 10)

    -- 8. Limite de carga insuficiente para uma disciplina obrigatória
    let cfgInsuf = ConfiguracaoPlano 30 False ChegarAoTCC
    case simularTrajetoria cfgInsuf ppc traj5 of
        Left (CargaInsuficienteParaDisciplina _ _ _ _) ->
            assertBool "Detecta limite de carga horária insuficiente" True
        _ -> assertBool "Detecta limite de carga horária insuficiente" False

    putStrLn "=== Todos os testes passaram com sucesso! ==="