
import System.IO


data Tarefa = Tarefa String deriving (Show, Eq)

descricaoTarefa :: Tarefa -> String
descricaoTarefa (Tarefa desc) = desc


adicionarTarefa :: String -> [Tarefa] -> [Tarefa]
adicionarTarefa desc tarefas = tarefas ++ [Tarefa desc]


removerTarefa :: Int -> [Tarefa] -> [Tarefa]
removerTarefa indice tarefas
    | indice < 0 || indice >= length tarefas = tarefas
    | otherwise = take indice tarefas ++ drop (indice + 1) tarefas


exibirTarefas :: [Tarefa] -> IO ()
exibirTarefas [] = putStrLn "Nada a ser feito."
exibirTarefas tarefas = do
    putStrLn "\n=== LISTA TO DO ==="
    mapM_ (\(i, tarefa) -> putStrLn $ show i ++ ". " ++ descricaoTarefa tarefa) 
          (zip [0..] tarefas)
    putStrLn "========================\n"


exibirMenu :: IO ()
exibirMenu = do
    putStrLn "\n=== GERENCIADOR DE TAREFAS ==="
    putStrLn "1. Adicionar nova tarefa"
    putStrLn "2. Remover tarefa existente"
    putStrLn "3. Exibir lista de tarefas"
    putStrLn "4. Sair do programa"
    putStr "Escolha uma opção (1-4): "
    hFlush stdout


lerEntrada :: IO String
lerEntrada = do
    entrada <- getLine
    return entrada

lerInteiro :: IO (Maybe Int)
lerInteiro = do
    entrada <- lerEntrada
    case reads entrada of
        [(n, "")] -> return (Just n)
        _ -> return Nothing


processarAdicao :: [Tarefa] -> IO [Tarefa]
processarAdicao tarefas = do
    putStr "Digite a descrição da nova tarefa: "
    hFlush stdout
    descricao <- lerEntrada
    if null (filter (/= ' ') descricao)
        then do
            putStrLn "Erro: A descrição da tarefa não pode estar vazia!"
            return tarefas
        else do
            let novasTarefas = adicionarTarefa descricao tarefas
            putStrLn "Tarefa adicionada com sucesso!"
            return novasTarefas


processarRemocao :: [Tarefa] -> IO [Tarefa]
processarRemocao [] = do
    putStrLn "Não há tarefas para remover!"
    return []
processarRemocao tarefas = do
    exibirTarefas tarefas
    putStr "Digite o número da tarefa a ser removida: "
    hFlush stdout
    maybeIndice <- lerInteiro
    case maybeIndice of
        Nothing -> do
            putStrLn "Erro: Por favor, digite um número válido!"
            return tarefas
        Just indice -> 
            if indice < 0 || indice >= length tarefas
                then do
                    putStrLn "Erro: Número de tarefa inválido!"
                    return tarefas
                else do
                    let novasTarefas = removerTarefa indice tarefas
                    putStrLn "Tarefa removida com sucesso!"
                    return novasTarefas


processarEscolha :: Int -> [Tarefa] -> IO [Tarefa]
processarEscolha opcao tarefas
    | opcao == 1 = processarAdicao tarefas
    | opcao == 2 = processarRemocao tarefas
    | opcao == 3 = do
        exibirTarefas tarefas
        return tarefas
    | opcao == 4 = do
        putStrLn "Programa encerrado."
        return tarefas
    | otherwise = do
        putStrLn "Erro: Opção inválida! Por favor, escolha uma opção entre 1 e 4."
        return tarefas


loopPrincipal :: [Tarefa] -> IO ()
loopPrincipal tarefas = do
    exibirMenu
    maybeOpcao <- lerInteiro
    case maybeOpcao of
        Nothing -> do
            putStrLn "Número Inválido, tente novamente!"
            loopPrincipal tarefas
        Just 4 -> do
            _ <- processarEscolha 4 tarefas
            return ()
        Just opcao -> do
            novasTarefas <- processarEscolha opcao tarefas
            loopPrincipal novasTarefas


boasVindas :: IO ()
boasVindas = do
    putStrLn "================================================"
    putStrLn "    BEM-VINDO A LISTA TO DO"
    putStrLn "================================================"
    putStrLn "Obrigado por usar nosso programa!"


main :: IO ()
main = do
    boasVindas
    loopPrincipal []