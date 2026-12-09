--estabelece a comunicação com o navegador.

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}

module WebServer (iniciarServidor) where

import Web.Scotty
import GHC.Generics (Generic)
import Data.Aeson (ToJSON, FromJSON)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Lazy as BL
import Data.List (nub)
import Data.IORef (newIORef, readIORef, modifyIORef')
import Control.Monad.IO.Class (liftIO)

import Types
import Trajectory (normalizarID, inicializarProgressaoIdeal, atualizarSituacao, alterarQuebra, requisitosQuebrados, invalidarSuposicoesComQuebras)
import Eligibility (podeCursar)
import Planner (simularTrajetoria, calcularMarcosTCC, matrizCaminhoTCC, matrizCaminhoTCCPara, contarDependentes, profundidadeDependentes)
import Explanation (diagnosticarMatriz, gerarAvisosIncerteza, compararRotas, formatarMotivo)

data EstadoServidor = EstadoServidor
    { srvPPCs        :: [PPC]
    , srvPPCAtivo    :: PPC
    , srvTrajetoria  :: Trajetoria
    , srvConfig      :: ConfiguracaoPlano
    , srvUltimaRota  :: Maybe RotaCompleta
    , srvMarcacoes   :: Map.Map DisciplinaID EstadoDisciplina
    , srvIniciado    :: Bool
    }

data NoDTO = NoDTO
    { noId            :: Text
    , noNome          :: Text
    , noSemestre      :: Int
    , noCargaHoraria  :: Int
    , noPreRequisitos :: [Text]
    , noQuebras       :: [Text]
    , noSemestrePlanejadoCurso :: Maybe Int
    , noOferta :: Text
    , noOfertaEspecifica :: [Int]
    , noSemestreMinimo :: Int
    , noEstadoAtual   :: Text
    , noAdiadaManualmente :: Bool
    , noCategoria     :: Text
    , noDetalhe       :: Text
    , noMotivos       :: [Text]
    , noNoCaminhoTCC  :: Bool
    , noSemestrePlanejado :: Maybe Int
    } deriving (Show, Generic, ToJSON)

data SemestreSimuladoDTO = SemestreSimuladoDTO
    { semNumero      :: Int
    , semHoras       :: Int
    , semDisciplinas :: [Text]
    , semIds         :: [Text]
    } deriving (Show, Generic, ToJSON)

data PPCResumoDTO = PPCResumoDTO
    { ppcId          :: Text
    , ppcInstituicao :: Text
    , ppcCurso       :: Text
    , ppcVersao      :: Text
    } deriving (Show, Generic, ToJSON)

data AvaliacaoManualDTO = AvaliacaoManualDTO
    { altHorasTotais     :: Int
    , altDesbloqueios    :: Int
    , altProfundidadeMax :: Int
    , altPontuacao       :: Double
    } deriving (Show, Generic, ToJSON)

data AvaliacaoManualRespostaDTO = AvaliacaoManualRespostaDTO
    { manValido    :: Bool
    , manAvisos    :: [Text]
    , manAvaliacao :: AvaliacaoManualDTO
    } deriving (Show, Generic, ToJSON)

data EstadoRespostaDTO = EstadoRespostaDTO
    { respIniciado         :: Bool
    , respPPCsDisponiveis  :: [PPCResumoDTO]
    , respPPCAtivo         :: PPCResumoDTO
    , respMarcacoesManuais :: Int
    , respSemestreRef      :: Int
    , respLimiteHoras      :: Int
    , respModoOferta       :: Text
    , respPlanoBaseIds     :: [Text]
    , respEtapasTCCIds     :: [Text]
    , respDesbloqueioTCC   :: Maybe Int
    , respConclusaoTCC     :: Maybe Int
    , respConclusaoCurso   :: Maybe Int
    , respNos              :: [NoDTO]
    , respTrajetoTCC       :: [SemestreSimuladoDTO]
    , respAvisosIncerteza  :: [Text]
    , respDiffAnterior     :: Maybe DiffRota
    , respMensagem         :: Text
    } deriving (Show, Generic, ToJSON)

data ConfigurarRequisicaoDTO = ConfigurarRequisicaoDTO
    { reqPPCId       :: Maybe Text
    , reqSemestreRef :: Int
    , reqLimiteHoras :: Int
    , reqModoOferta  :: Maybe Text
    , reqResetar     :: Maybe Bool
    } deriving (Show, Generic, FromJSON)

data EditarRequisicaoDTO = EditarRequisicaoDTO
    { reqCodigo :: Text
    , reqEstado :: Text
    } deriving (Show, Generic, FromJSON)

data QuebraRequisicaoDTO = QuebraRequisicaoDTO
    { reqDisciplinaQuebra :: Text
    , reqPreRequisitoQuebra :: Text
    , reqQuebraAtiva :: Bool
    } deriving (Show, Generic, FromJSON)

data EditarLoteRequisicaoDTO = EditarLoteRequisicaoDTO
    { reqCodigosLote :: [Text]
    , reqEstadoLote  :: Text
    } deriving (Show, Generic, FromJSON)

data AvaliarManualReqDTO = AvaliarManualReqDTO
    { reqCodigosManuais :: [Text]
    } deriving (Show, Generic, FromJSON)

estadoParaTexto :: EstadoDisciplina -> Text
estadoParaTexto st = case st of
    ConcluidaConfirmada   -> "ConcluidaConfirmada"
    ConcluidaPorSuposicao -> "ConcluidaPorSuposicao"
    EmAndamento           -> "EmAndamento"
    Pendente              -> "Pendente"
    Reprovada             -> "Reprovada"
    NaoInformada          -> "NaoInformada"
    Dispensada            -> "Dispensada"

textoParaEstado :: Text -> Maybe EstadoDisciplina
textoParaEstado txt = case txt of
    "ConcluidaConfirmada"   -> Just ConcluidaConfirmada
    "Concluida"             -> Just ConcluidaConfirmada
    "ConcluidaPorSuposicao" -> Just ConcluidaPorSuposicao
    "EmAndamento"           -> Just EmAndamento
    "Pendente"              -> Just Pendente
    "Reprovada"             -> Just Reprovada
    "NaoInformada"          -> Just NaoInformada
    "Dispensada"            -> Just Dispensada
    _                       -> Nothing

paraPPCResumo :: PPC -> PPCResumoDTO
paraPPCResumo p =
    let PPCID pid = idPPC p
    in PPCResumoDTO pid (instituicao p) (curso p) (versaoPPC p)

paraNoDTO :: Set.Set DisciplinaID -> Map.Map DisciplinaID Int -> Map.Map DisciplinaID Int -> Trajetoria -> ExplicacaoDisciplina -> NoDTO
paraNoDTO cadeiaTCC mapaPlanejado mapaCurso traj ex =
    let d                = expDisciplina ex
        DisciplinaID cod = idDisciplina d
        reqs             = [ r | DisciplinaID r <- extrairIdsRegra (regraPreReq d) ]
        est              = Map.findWithDefault NaoInformada (idDisciplina d) (estadoDisciplinas traj)
        (cat, mots)      = case expStatus ex of
            JaCumpridaConfirmada    -> ("cumprida", [])
            JaDispensada            -> ("cumprida", [])
            JaCumpridaSuposicao     -> ("suposicao", [])
            CursandoAtualmente      -> ("cursando", [])
            SugeridaNoSemestre s _  -> (if s == semestreRef traj then "sugerida" else "adiada", [])
            AdiadaPorCargaHoraria _ -> ("adiada", [])
            Bloqueada ms            -> ("bloqueada", map formatarMotivo ms)
            ForaDoEscopoTCC         -> ("adiada", [])
    in NoDTO
        { noId            = cod
        , noNome          = nome d
        , noSemestre      = semestre d
        , noCargaHoraria  = cargaHoraria d
        , noPreRequisitos = reqs
        , noQuebras       = [r | DisciplinaID r <- requisitosQuebrados traj (idDisciplina d)]
        , noSemestrePlanejadoCurso = Map.lookup (idDisciplina d) mapaCurso
        , noOferta = case ofertaCadastrada d of
            Just OfertaSemestresImpares -> "impares"
            Just OfertaSemestresPares -> "pares"
            Just (OfertaEspecifica _) -> "especifica"
            _ -> "todo_semestre"
        , noOfertaEspecifica = case ofertaCadastrada d of
            Just (OfertaEspecifica xs) -> xs
            _ -> []
        , noSemestreMinimo = max (semestre d) (maybe 1 id (semestreMinimo d))
        , noEstadoAtual   = estadoParaTexto est
        , noAdiadaManualmente = idDisciplina d `Set.member` adiadasNoAtual traj
        , noCategoria     = cat
        , noDetalhe       = expResumo ex
        , noMotivos       = mots
        , noNoCaminhoTCC  = idDisciplina d `Set.member` cadeiaTCC
        , noSemestrePlanejado = Map.lookup (idDisciplina d) mapaPlanejado
        }

avaliarPlanoManual :: ConfiguracaoPlano -> PPC -> Trajetoria -> [DisciplinaID] -> AvaliacaoManualRespostaDTO
avaliarPlanoManual cfg ppc traj idsBrutos =
    let idsUnicos     = nub idsBrutos
        temDuplicadas = length idsUnicos /= length idsBrutos
        mapaDiscs     = Map.fromList [ (idDisciplina d, d) | d <- disciplinas ppc ]
        escolhidas    = [ d | cid <- idsUnicos, Just d <- [Map.lookup cid mapaDiscs] ]
        inelegiveis   = [ nome d | d <- escolhidas, not (podeCursar cfg d traj) ]
        horasTotais   = sum (map cargaHoraria escolhidas)
        excedeuHoras  = horasTotais > limiteCarga cfg
        subTCC        = matrizCaminhoTCC ppc
        setTCC        = Set.fromList (map idDisciplina subTCC)
        qtdTCC        = length [ d | d <- escolhidas, idDisciplina d `Set.member` setTCC ]
        desbloq       = sum (map (contarDependentes subTCC . idDisciplina) escolhidas)
        profMax       = if null escolhidas then 0 else maximum (map (profundidadeDependentes subTCC . idDisciplina) escolhidas)
        taxa          = if limiteCarga cfg <= 0 then 0.0 else min 1.0 (fromIntegral horasTotais / fromIntegral (limiteCarga cfg))
        pontos        = fromIntegral qtdTCC * 25.0 + fromIntegral desbloq * 8.0 + fromIntegral profMax * 12.0 + taxa * 30.0
        avisos        = concat
            [ [ "Disciplinas duplicadas foram ignoradas." | temDuplicadas ]
            , [ "Inelegível (pré-requisitos pendentes ou já cursada): " <> T.intercalate ", " inelegiveis | not (null inelegiveis) ]
            , [ "Limite de horas excedido (" <> T.pack (show horasTotais) <> "h / " <> T.pack (show (limiteCarga cfg)) <> "h)." | excedeuHoras ]
            ]
    in AvaliacaoManualRespostaDTO
        { manValido    = null inelegiveis && not excedeuHoras
        , manAvisos    = avisos
        , manAvaliacao = AvaliacaoManualDTO horasTotais desbloq profMax pontos
        }

aplicarLote :: [Disciplina] -> EstadoDisciplina -> [DisciplinaID] -> Trajetoria -> (Trajetoria, [DisciplinaID])
aplicarLote matriz novoEst ids trajInicial =
    foldl (\(accTraj, accQueb) cid ->
            case atualizarSituacao matriz cid novoEst accTraj of
                Right (t', q') -> (t', nub (accQueb ++ q'))
                Left _         -> (accTraj, accQueb)
          ) (trajInicial, []) ids

calcularResposta :: EstadoServidor -> [DisciplinaID] -> Text -> (RotaCompleta, EstadoRespostaDTO)
calcularResposta srv quebradasIds msg =
    let ppc       = srvPPCAtivo srv
        traj      = srvTrajetoria srv
        cfg       = srvConfig srv
        cadeiaTCC = Set.fromList (map idDisciplina (matrizCaminhoTCCPara ppc traj))
        semsPlan  = either (const []) id (simularTrajetoria cfg ppc traj)
        (mDesb, mTCC, mCurso) = calcularMarcosTCC cfg ppc traj
        exps      = diagnosticarMatriz cfg ppc traj semsPlan
        avisos    = gerarAvisosIncerteza ppc cfg traj
        planejado = Map.fromListWith min
            [ (idDisciplina d, spNumero sp) | sp <- semsPlan, d <- spDisciplinas sp ]
        semsCurso = either (const []) id (simularTrajetoria (cfg { objetivoAlvo = ConcluirCurso }) ppc traj)
        planejadoCurso = Map.fromListWith min
            [(idDisciplina d, spNumero sp) | sp <- semsCurso, d <- spDisciplinas sp]
        nos       = map (paraNoDTO cadeiaTCC planejado planejadoCurso traj) exps
        idsBase   = case semsPlan of
            (s0:_) -> [ cod | d <- spDisciplinas s0, let DisciplinaID cod = idDisciplina d ]
            []     -> []
        idsEtapas = [ cod | DisciplinaID cod <- etapasTCC ppc ]
        trajDTO   =
            [ SemestreSimuladoDTO
                (spNumero sp)
                (spCargaTotal sp)
                (map nome (spDisciplinas sp))
                [ cod | d <- spDisciplinas sp, let DisciplinaID cod = idDisciplina d ]
            | sp <- semsPlan
            ]

        novaRota  = RotaCompleta
            { rotaSemestres            = semsPlan
            , rotaSemestreDesbloqueio  = mDesb
            , rotaSemestreConclusaoTCC = mTCC
            , rotaSemestreCursoTotal   = mCurso
            , rotaExplicacoes          = exps
            , rotaAvisosIncerteza      = avisos
            , rotaDiffAnterior         = Nothing
            }
        diffRota  = if srvIniciado srv
                    then compararRotas (disciplinas ppc) (srvUltimaRota srv) novaRota quebradasIds
                    else Nothing
        rotaFinal = novaRota { rotaDiffAnterior = diffRota }

        respDTO   = EstadoRespostaDTO
            { respIniciado         = srvIniciado srv
            , respPPCsDisponiveis  = map paraPPCResumo (srvPPCs srv)
            , respPPCAtivo         = paraPPCResumo ppc
            , respMarcacoesManuais = Map.size (srvMarcacoes srv)
            , respSemestreRef      = semestreRef traj
            , respLimiteHoras      = limiteCarga cfg
            , respModoOferta       = if considerarOferta cfg then "par_impar" else "adiantamento"
            , respPlanoBaseIds     = if srvIniciado srv then idsBase else []
            , respEtapasTCCIds     = idsEtapas
            , respDesbloqueioTCC   = mDesb
            , respConclusaoTCC     = mTCC
            , respConclusaoCurso   = mCurso
            , respNos              = nos
            , respTrajetoTCC       = if srvIniciado srv then trajDTO else []
            , respAvisosIncerteza  = if srvIniciado srv then avisos else []
            , respDiffAnterior     = diffRota
            , respMensagem         = msg
            }
    in (rotaFinal, respDTO)

iniciarServidor :: [PPC] -> Trajetoria -> IO ()
iniciarServidor ppcs trajInicial = do
    ppc0 <- case ppcs of
        (p:_) -> pure p
        []    -> ioError (userError "Nenhum PPC cadastrado.")
    let cfg0 = ConfiguracaoPlano 420 True ChegarAoTCC
    refSrv <- newIORef (EstadoServidor ppcs ppc0 trajInicial cfg0 Nothing Map.empty False)

    putStrLn "\n[PlanGrad Visual] Abra no navegador: http://localhost:3000"
    scotty 3000 $ do
        let servirArquivo tipo caminho = do
                bytes <- liftIO (BL.readFile caminho)
                setHeader "Content-Type" tipo
                setHeader "Cache-Control" "no-cache"
                raw bytes
            pagina = servirArquivo "text/html; charset=utf-8" "static/index.html"
            css = servirArquivo "text/css; charset=utf-8" "static/styles.css"
            js = servirArquivo "application/javascript; charset=utf-8" "static/app.js"

        get "/" pagina
        get "/index.html" pagina
        get "/static/index.html" pagina
        get "/styles.css" css
        get "/static/styles.css" css
        get "/app.js" js
        get "/static/app.js" js

        get "/api/estado" $ do
            srv <- liftIO (readIORef refSrv)
            let (_, dto) = calcularResposta srv [] "Aguardando simulação."
            json dto

        post "/api/configurar" $ do
            req <- jsonData :: ActionM ConfigurarRequisicaoDTO
            srv <- liftIO (readIORef refSrv)
            let ppcSel = case reqPPCId req of
                    Just pid -> case [ p | p <- srvPPCs srv, let PPCID c = idPPC p, c == pid ] of
                        (p:_) -> p
                        []    -> srvPPCAtivo srv
                    Nothing -> srvPPCAtivo srv
            let novoSem    = max 1 (reqSemestreRef req)
            let novoLimite = min 600 (max 30 (reqLimiteHoras req))
            let usaOferta  = reqModoOferta req /= Just "adiantamento"
            let novaCfg    = ConfiguracaoPlano novoLimite usaOferta ChegarAoTCC
            let anterior = srvTrajetoria srv
            let preservar = srvIniciado srv && ppcBase anterior == idPPC ppcSel && reqResetar req /= Just True
            let marcacoes = if preservar then srvMarcacoes srv else Map.empty
            let quebras = if preservar then quebrasRequisitos anterior else Map.empty
            let ideal = inicializarProgressaoIdeal ppcSel novoSem
            let estados = Map.union marcacoes (estadoDisciplinas ideal)
            let adiadas = Map.keysSet (Map.filter (`elem` [Pendente, Reprovada]) marcacoes)
            let (estadosValidos, _) = invalidarSuposicoesComQuebras (disciplinas ppcSel) quebras estados
            let novaTraj = if preservar && semestreRef anterior == novoSem
                           then anterior
                           else ideal { estadoDisciplinas = estadosValidos, quebrasRequisitos = quebras, adiadasNoAtual = adiadas }
            let srvBase = srv { srvPPCAtivo = ppcSel, srvTrajetoria = novaTraj, srvConfig = novaCfg, srvUltimaRota = Nothing, srvMarcacoes = marcacoes, srvIniciado = True }
            let (rotaNova, dto) = calcularResposta srvBase [] "Trajeto até o TCC calculado."
            liftIO (modifyIORef' refSrv (\_ -> srvBase { srvUltimaRota = Just rotaNova }))
            json dto

        post "/api/editar" $ do
            req <- jsonData :: ActionM EditarRequisicaoDTO
            srv <- liftIO (readIORef refSrv)
            case textoParaEstado (reqEstado req) of
                Nothing -> do
                    let (_, dto) = calcularResposta srv [] "Estado inválido."
                    json dto
                Just novoEstado -> do
                    let idDisc = normalizarID (T.unpack (reqCodigo req))
                    case atualizarSituacao (disciplinas (srvPPCAtivo srv)) idDisc novoEstado (srvTrajetoria srv) of
                        Left erro -> do
                            let (_, dto) = calcularResposta srv [] (T.pack erro)
                            json dto
                        Right (novaTraj, quebradas) -> do
                            let srvAtual = srv { srvTrajetoria = novaTraj, srvMarcacoes = Map.insert idDisc novoEstado (srvMarcacoes srv), srvIniciado = True }
                            let (rotaNova, dto) = calcularResposta srvAtual quebradas "Situação atualizada!"
                            liftIO (modifyIORef' refSrv (\_ -> srvAtual { srvUltimaRota = Just rotaNova }))
                            json dto

        post "/api/quebra" $ do
            req <- jsonData :: ActionM QuebraRequisicaoDTO
            srv <- liftIO (readIORef refSrv)
            let alvo = normalizarID (T.unpack (reqDisciplinaQuebra req))
            let pre = normalizarID (T.unpack (reqPreRequisitoQuebra req))
            let etapas = etapasTCC (srvPPCAtivo srv)
            let protegida = considerarOferta (srvConfig srv) && reqQuebraAtiva req && (pre, alvo) `elem` zip etapas (drop 1 etapas)
            let resultado = if protegida then Left "A aprovação da etapa anterior do TCC é exigida na oferta regular."
                            else alterarQuebra (disciplinas (srvPPCAtivo srv)) alvo pre (reqQuebraAtiva req) (srvTrajetoria srv)
            case resultado of
                Left erro -> do
                    let (_, dto) = calcularResposta srv [] (T.pack erro)
                    json dto
                Right (novaTraj, quebradas) -> do
                    let srvAtual = srv { srvTrajetoria = novaTraj, srvIniciado = True }
                    let (rotaNova, dto) = calcularResposta srvAtual quebradas "Cenário de quebra atualizado."
                    liftIO (modifyIORef' refSrv (\_ -> srvAtual { srvUltimaRota = Just rotaNova }))
                    json dto

        post "/api/editar-lote" $ do
            req <- jsonData :: ActionM EditarLoteRequisicaoDTO
            srv <- liftIO (readIORef refSrv)
            case textoParaEstado (reqEstadoLote req) of
                Nothing -> do
                    let (_, dto) = calcularResposta srv [] "Estado inválido."
                    json dto
                Just novoEstado -> do
                    let ids = map (normalizarID . T.unpack) (reqCodigosLote req)
                    let (novaTraj, quebradas) = aplicarLote (disciplinas (srvPPCAtivo srv)) novoEstado ids (srvTrajetoria srv)
                    let validos = filter (\cid -> Map.member cid (estadoDisciplinas novaTraj)) ids
                    let marcacoes = foldl (\acc cid -> Map.insert cid novoEstado acc) (srvMarcacoes srv) validos
                    let srvAtual = srv { srvTrajetoria = novaTraj, srvMarcacoes = marcacoes, srvIniciado = True }
                    let (rotaNova, dto) = calcularResposta srvAtual quebradas "Semestre atualizado!"
                    liftIO (modifyIORef' refSrv (\_ -> srvAtual { srvUltimaRota = Just rotaNova }))
                    json dto

        post "/api/avaliar-manual" $ do
            req <- jsonData :: ActionM AvaliarManualReqDTO
            srv <- liftIO (readIORef refSrv)
            let ids = map (normalizarID . T.unpack) (reqCodigosManuais req)
            json (avaliarPlanoManual (srvConfig srv) (srvPPCAtivo srv) (srvTrajetoria srv) ids)