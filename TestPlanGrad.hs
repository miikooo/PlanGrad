--contém os testes automatizados.

{-# LANGUAGE OverloadedStrings #-}

module Main where

import Types
import Curriculum (carregarRepositorioPPCs)
import Graphs (validarPPC)
import Trajectory (inicializarProgressaoIdeal, atualizarSituacao, alterarQuebra)
import Eligibility (estaLiberada, podeCursar, ofertaCompativel)
import Planner (simularTrajetoria, calcularMarcosTCC)
import qualified Data.Map as Map
import qualified Data.Set as Set

assertBool :: String -> Bool -> IO ()
assertBool nomeTeste cond =
    if cond
        then putStrLn $ "[PASS] " ++ nomeTeste
        else ioError (userError $ "[FAIL] " ++ nomeTeste)

main :: IO ()
main = do
    putStrLn "=== Executando Testes Automatizados do PlanGrad ==="
    let ppcVazio = PPC (PPCID "V") "Inst" "Curso" "1" "2026" "Teste" Nothing HorasAula [] []
    assertBool "Rejeita currículo vazio" (validarPPC ppcVazio == Left CurriculoVazio)
    let dA = Disciplina (DisciplinaID "A") "Mat A" 1 60 (Obrigatorio (DisciplinaID "B")) Nothing Nothing
    let dB = Disciplina (DisciplinaID "B") "Mat B" 2 60 (Obrigatorio (DisciplinaID "A")) Nothing Nothing
    let ppcCiclo = ppcVazio { etapasTCC = [DisciplinaID "B"], disciplinas = [dA, dB] }
    assertBool "Detecta ciclo de dependências" (validarPPC ppcCiclo == Left CicloDetectado)
    ppcs <- carregarRepositorioPPCs
    ppc <- case ppcs of
        []    -> ioError (userError "[FAIL] Nenhum PPC oficial carregado")
        (p:_) -> do
            assertBool "Carrega PPC oficial do repositório" True
            pure p

    assertBool "PPC oficial passa na validação estrutural" (validarPPC ppc == Right ())
    let traj5 = inicializarProgressaoIdeal ppc 5
    assertBool "Pré-Cálculo (1º sem) inicia como ConcluidaPorSuposicao"
        (Map.lookup (DisciplinaID "CCB0907") (estadoDisciplinas traj5) == Just ConcluidaPorSuposicao)
    assertBool "Cálculo III (5º sem) inicia como Pendente"
        (Map.lookup (DisciplinaID "CCB0931") (estadoDisciplinas traj5) == Just Pendente)
    let cfg400 = ConfiguracaoPlano 400 False ChegarAoTCC
    let (mDesb400, mTCC400, mCurso400) = calcularMarcosTCC cfg400 ppc traj5
    assertBool "Projeto de TCC inicia somente a partir do 7º semestre" (mDesb400 == Just 7)
    assertBool "Conclui TCC no 8º semestre (etapas separadas)" (mTCC400 == Just 8)
    assertBool "Curso completo termina no mínimo junto com o TCC" (mCurso400 >= mTCC400)
    let traj1 = inicializarProgressaoIdeal ppc 1
    let (mDesb1, mTCC1, _) = calcularMarcosTCC cfg400 ppc traj1
    assertBool "Iniciando no 1º semestre, Projeto de TCC também aguarda o 7º semestre" (mDesb1 == Just 7)
    assertBool "Iniciando no 1º semestre, TCC conclui no 8º semestre" (mTCC1 == Just 8)
    let cfg360 = ConfiguracaoPlano 360 False ChegarAoTCC
    let (_, mTCC360, mCurso360) = calcularMarcosTCC cfg360 ppc traj5
    assertBool "Com carga padrão de 360h, TCC conclui no 8º sem. e curso completo não termina antes"
        (mTCC360 == Just 8 && mCurso360 >= mTCC360)
    case atualizarSituacao (disciplinas ppc) (DisciplinaID "CCB0907") Pendente traj5 of
        Left err -> ioError (userError err)
        Right (trajAlterada, quebradas) -> do
            assertBool "Invalida Cálculo I e Cálculo II em cascata"
                (DisciplinaID "CCB0917" `elem` quebradas && DisciplinaID "CCB0925" `elem` quebradas)
            let (_, mTCC2, _) = calcularMarcosTCC cfg400 ppc trajAlterada
            assertBool "Previsão de conclusão do TCC é adiada após registrar pendência"
                (maybe False (> 8) mTCC2)
    let cfgInsuf = ConfiguracaoPlano 30 False ChegarAoTCC
    case simularTrajetoria cfgInsuf ppc traj5 of
        Left (CargaInsuficienteParaDisciplina _ _ _ _) ->
            assertBool "Detecta limite de carga horária insuficiente" True
        _ -> assertBool "Detecta limite de carga horária insuficiente" False

    let cfgCurso = cfg400 { objetivoAlvo = ConcluirCurso }
    let [paradigmas] = filter (\d -> idDisciplina d == DisciplinaID "CCB0922") (disciplinas ppc)
    assertBool "Paradigmas pertence ao terceiro semestre" (semestre paradigmas == 3)
    let Right (trajAlg, _) = atualizarSituacao (disciplinas ppc) (DisciplinaID "CCB0901") ConcluidaConfirmada traj1
    assertBool "Paradigmas não é sugerida antes do terceiro semestre" (not (podeCursar cfgCurso paradigmas trajAlg))
    let Right semsCurso = simularTrajetoria cfgCurso ppc traj1
    assertBool "Todas as novas alocações respeitam o semestre do PPC" (and [spNumero sp >= semestre d | sp <- semsCurso, d <- spDisciplinas sp])
    let alvo = DisciplinaID "CCB0932"
    let preA = DisciplinaID "CCB0901"
    let preB = DisciplinaID "CCB0916"
    let preC = DisciplinaID "CCB0925"
    let [metodos] = filter (\d -> idDisciplina d == alvo) (disciplinas ppc)
    let trajTeste = traj1 { semestreRef = 5 }
    let Right (t1, _) = alterarQuebra (disciplinas ppc) alvo preA True trajTeste
    assertBool "Quebra não aprova o pré-requisito" (Map.lookup preA (estadoDisciplinas t1) == Just Pendente)
    assertBool "Uma quebra não libera os demais requisitos" (not (estaLiberada metodos t1))
    let Right (t2, _) = alterarQuebra (disciplinas ppc) alvo preB True t1
    let Right (t3, _) = alterarQuebra (disciplinas ppc) alvo preC True t2
    assertBool "Quebras específicas liberam somente a disciplina alvo" (estaLiberada metodos t3 && Map.lookup preB (estadoDisciplinas t3) == Just Pendente)
    let Right (t4, _) = alterarQuebra (disciplinas ppc) alvo preC False t3
    assertBool "Remover quebra volta a exigir o pré-requisito" (not (estaLiberada metodos t4))
    let Right (t5, _) = atualizarSituacao (disciplinas ppc) alvo ConcluidaConfirmada t4
    assertBool "Confirmar aprovação não conclui os pré-requisitos" (Map.lookup preC (estadoDisciplinas t5) == Just Pendente)
    let a = Disciplina (DisciplinaID "X") "X" 1 60 SemPreRequisito Nothing Nothing
    let b = Disciplina (DisciplinaID "Y") "Y" 2 60 (Obrigatorio (idDisciplina a)) Nothing Nothing
    let ppcPequeno = ppcVazio { etapasTCC = [idDisciplina b], disciplinas = [a,b] }
    let cfgPequeno = ConfiguracaoPlano 420 False ConcluirCurso
    let ref5 = inicializarProgressaoIdeal ppcPequeno 5
    let Right (tPendente, _) = atualizarSituacao [a,b] (idDisciplina a) Pendente ref5
    let periodo t cid = [spNumero sp | Right ss <- [simularTrajetoria cfgPequeno ppcPequeno t], sp <- ss, d <- spDisciplinas sp, idDisciplina d == cid]
    assertBool "Ainda não exclui a disciplina do semestre atual" (periodo tPendente (idDisciplina a) == [6])
    assertBool "Dependente não é planejada antes da conclusão prevista" (periodo tPendente (idDisciplina b) == [7])
    assertBool "Estado acadêmico continua pendente" (Map.lookup (idDisciplina a) (estadoDisciplinas tPendente) == Just Pendente)
    let Right (tCursando, _) = atualizarSituacao [a,b] (idDisciplina a) EmAndamento tPendente
    assertBool "Estou cursando vincula ao semestre atual" (periodo tCursando (idDisciplina a) == [5] && Set.notMember (idDisciplina a) (adiadasNoAtual tCursando))
    assertBool "Dependente de matéria em curso só pode entrar depois" (periodo tCursando (idDisciplina b) == [6])
    let Right (tReprovada, _) = atualizarSituacao [a,b] (idDisciplina a) Reprovada tCursando
    assertBool "Reprovada só é planejada a partir do próximo semestre" (periodo tReprovada (idDisciplina a) == [6])
    let Right (tSugerida, _) = atualizarSituacao [a,b] (idDisciplina a) NaoInformada tPendente
    assertBool "Permitir sugestão libera o semestre atual sem confirmar matrícula" (periodo tSugerida (idDisciplina a) == [5] && Map.lookup (idDisciplina a) (estadoDisciplinas tSugerida) == Just NaoInformada)
    let ideal1 = inicializarProgressaoIdeal ppcPequeno 1
    assertBool "Progressão ideal permanece disponível desde o primeiro semestre" (periodo ideal1 (idDisciplina a) == [1] && periodo ideal1 (idDisciplina b) == [2])
    let Right (tQuebra, _) = alterarQuebra [a,b] (idDisciplina b) (idDisciplina a) True tPendente
    assertBool "Quebra específica não força matrícula da disciplina adiada" (periodo tQuebra (idDisciplina a) == [6] && periodo tQuebra (idDisciplina b) == [5])
    let cfgAnual = ConfiguracaoPlano 420 True ConcluirCurso
    let projeto = DisciplinaID "CCB0946"
    let tcc = DisciplinaID "CCB0949"
    let periodoAnual t cid = [spNumero sp | Right ss <- [simularTrajetoria cfgAnual ppc t], sp <- ss, d <- spDisciplinas sp, idDisciplina d == cid]
    assertBool "Oferta anual respeita a paridade do PPC" (and [ofertaCompativel cfgAnual d (semestre d) && not (ofertaCompativel cfgAnual d (semestre d + 1)) | d <- disciplinas ppc])
    assertBool "Trajetória ideal inicia projeto no 7 e termina TCC no 8" (periodoAnual traj1 projeto == [7] && periodoAnual traj1 tcc == [8])
    let traj7 = inicializarProgressaoIdeal ppc 7
    let Right (projetoAdiado, _) = atualizarSituacao (disciplinas ppc) projeto Pendente traj7
    assertBool "Projeto adiado no 7 aguarda 9, TCC segue no 10" (periodoAnual projetoAdiado projeto == [9] && periodoAnual projetoAdiado tcc == [10])
    let traj8 = inicializarProgressaoIdeal ppc 8
    let Right (tccAdiado, _) = atualizarSituacao (disciplinas ppc) tcc Pendente traj8
    assertBool "TCC adiado aguarda próximo semestre par sem repetir projeto" (null (periodoAnual tccAdiado projeto) && periodoAnual tccAdiado tcc == [10])
    let Right (parAdiada, _) = atualizarSituacao (disciplinas ppc) (idDisciplina paradigmas) Pendente traj5
    assertBool "Paradigmas não é deslocada para semestre par" (periodoAnual parAdiada (idDisciplina paradigmas) == [7])
    putStrLn "=== Todos os testes passaram com sucesso! ==="