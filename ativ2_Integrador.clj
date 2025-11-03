(ns atividades.ativ2_Integrador
  (:require [clojure.string :as s]))

(defn ler-alunos []
  (println "\n1 - CADASTRO DE ALUNOS \n")
  (loop [lista []]
    (print "Nome do aluno (Deixe em branco para sair): ")
    (flush)
    (let [nome (read-line)]
      (if (s/blank? nome)
        lista
        (do
          (print "Nota: ")
          (flush)
          (let [nota (Double/parseDouble (read-line))
                aluno {:nome nome :nota nota}]
            (recur (conj lista aluno))))))))

(defn definir-status [aluno]
  (assoc aluno :status (if (>= (:nota aluno) 6.0) "Aprovado" "Reprovado")))

(defn gerar-relatorio [alunos]
  (if (empty? alunos)
    (println "\nNenhum aluno cadastrado.")
    (let [alunos-com-status (map definir-status alunos)
          aprovados (filter #(= "Aprovado" (:status %)) alunos-com-status)
          media (if (pos? (count alunos-com-status))
                  (/ (reduce + (map :nota alunos-com-status))
                     (count alunos-com-status))
                  0)]
      (println "\n2 - RELATÓRIO DE NOTAS\n")
      (doseq [a aprovados]
        (println (str (:nome a) " - " (:nota a) " - " (:status a))))
      (println "Média geral da turma:" (format "%.2f" media)))))

(defn mostrar-estatisticas [alunos]
  (if (empty? alunos)
    (println "\nNenhum aluno cadastrado.")
    (let [alunos-status (map definir-status alunos)
          total (count alunos-status)
          qtd-aprovados (count (filter #(= "Aprovado" (:status %)) alunos-status))
          qtd-reprovados (- total qtd-aprovados)
          notas (map :nota alunos-status)
          maior (apply max notas)
          menor (apply min notas)
          media (/ (reduce + notas) total)]
      (println "\n3 - ESTATÍSTICAS GERAIS\n")
      (println "Total de alunos:" total)
      (println "Aprovados:" qtd-aprovados)
      (println "Reprovados:" qtd-reprovados)
      (println "Maior nota:" maior)
      (println "Menor nota:" menor)
      (println "Média geral:" (format "%.2f" media)))))

(defn procurar-aluno [alunos]
  (if (empty? alunos)
    (println "\nNenhum aluno cadastrado.")
    (do
      (println "\n2 - RELATÓRIO DE NOTAS\n")
      (print "\nDigite o nome do aluno para buscar: ")
      (flush)
      (let [busca (read-line)
            alunos-status (map definir-status alunos)
            resultado (filter #(= (s/lower-case busca)
                                  (s/lower-case (:nome %)))
                              alunos-status)]
        (if (empty? resultado)
          (println "Aluno não encontrado.")
          (doseq [a resultado]
            (println (str (:nome a) " - " (:nota a) " - " (:status a)))))))))

(defn -main []
  (loop [registros []]
    (println "\n -- MENU DE OPÇÕES --\n")
    (println "1  -- Cadastrar alunos")
    (println "2  -- Relatório de notas")
    (println "3  -- Estatísticas gerais")
    (println "4  -- Buscar aluno")
    (println "0  -- Sair\n")
    (flush)
    (let [op (read-line)]
      (cond
        (= op "1") (recur (ler-alunos))
        (= op "2") (do (gerar-relatorio registros) (recur registros))
        (= op "3") (do (mostrar-estatisticas registros) (recur registros))
        (= op "4") (do (procurar-aluno registros) (recur registros))
        (= op "0") (println "bye bye :(")
        :else (do
                (println "Opção inválida.")
                (recur registros))))))