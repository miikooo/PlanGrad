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
import Graphs (ancestraisDeVarios)
import Trajectory (normalizarID, inicializarProgressaoIdeal, atualizarSituacao)
import Eligibility (podeCursar)
import Planner (simularTrajetoria, calcularMarcosTCC, matrizCaminhoTCC, contarDependentes, profundidadeDependentes)
import Explanation (diagnosticarMatriz, gerarAvisosIncerteza, compararRotas, formatarMotivo)

data EstadoServidor = EstadoServidor
    { srvPPCs        :: [PPC]
    , srvPPCAtivo    :: PPC
    , srvTrajetoria  :: Trajetoria
    , srvConfig      :: ConfiguracaoPlano
    , srvUltimaRota  :: Maybe RotaCompleta
    , srvIniciado    :: Bool
    }

data NoDTO = NoDTO
    { noId            :: Text
    , noNome          :: Text
    , noSemestre      :: Int
    , noCargaHoraria  :: Int
    , noPreRequisitos :: [Text]
    , noEstadoAtual   :: Text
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
    } deriving (Show, Generic, FromJSON)

data EditarRequisicaoDTO = EditarRequisicaoDTO
    { reqCodigo :: Text
    , reqEstado :: Text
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

paraNoDTO :: Set.Set DisciplinaID -> Map.Map DisciplinaID Int -> Trajetoria -> ExplicacaoDisciplina -> NoDTO
paraNoDTO cadeiaTCC mapaPlanejado traj ex =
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
        , noEstadoAtual   = estadoParaTexto est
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
        cadeiaTCC = ancestraisDeVarios (disciplinas ppc) (etapasTCC ppc)
        semsPlan  = either (const []) id (simularTrajetoria cfg ppc traj)
        (mDesb, mTCC, mCurso) = calcularMarcosTCC cfg ppc traj
        exps      = diagnosticarMatriz cfg ppc traj semsPlan
        avisos    = gerarAvisosIncerteza ppc cfg traj
        -- Em qual semestre da simulação cada disciplina foi planejada (a primeira ocorrência vale).
        planejado = Map.fromListWith min
            [ (idDisciplina d, spNumero sp) | sp <- semsPlan, d <- spDisciplinas sp ]
        nos       = map (paraNoDTO cadeiaTCC planejado traj) exps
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
    let cfg0 = ConfiguracaoPlano 400 False ChegarAoTCC
    refSrv <- newIORef (EstadoServidor ppcs ppc0 trajInicial cfg0 Nothing False)

    putStrLn "\n[PlanGrad Visual] Abra no navegador: http://localhost:3000"
    scotty 3000 $ do
        get "/" $ do
            htmlBytes <- liftIO (BL.readFile "static/index.html")
            setHeader "Content-Type" "text/html; charset=utf-8"
            raw htmlBytes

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
            let usaOferta  = reqModoOferta req == Just "par_impar"
            let novaCfg    = ConfiguracaoPlano novoLimite usaOferta ChegarAoTCC
            let novaTraj   = inicializarProgressaoIdeal ppcSel novoSem
            let srvBase    = srv { srvPPCAtivo = ppcSel, srvTrajetoria = novaTraj, srvConfig = novaCfg, srvUltimaRota = Nothing, srvIniciado = True }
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
                            let srvAtual = srv { srvTrajetoria = novaTraj, srvIniciado = True }
                            let (rotaNova, dto) = calcularResposta srvAtual quebradas "Situação atualizada!"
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
                    let srvAtual = srv { srvTrajetoria = novaTraj, srvIniciado = True }
                    let (rotaNova, dto) = calcularResposta srvAtual quebradas "Semestre atualizado!"
                    liftIO (modifyIORef' refSrv (\_ -> srvAtual { srvUltimaRota = Just rotaNova }))
                    json dto

        post "/api/avaliar-manual" $ do
            req <- jsonData :: ActionM AvaliarManualReqDTO
            srv <- liftIO (readIORef refSrv)
            let ids = map (normalizarID . T.unpack) (reqCodigosManuais req)
            json (avaliarPlanoManual (srvConfig srv) (srvPPCAtivo srv) (srvTrajetoria srv) ids)