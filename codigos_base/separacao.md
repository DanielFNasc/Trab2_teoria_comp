Opcao 1:
Pessoa 1 — Parser e lexer
Happy
Responsável pelo parserToDo.y.
● Implementar o lexer.
● Completar a gramática.
● Reconhecer variáveis, abstrações e aplicações.
● Testar a entrada de expressões textuais.
Entrega: texto convertido corretamente em Term.
Pessoa 2 — Conversão de nomes
De Bruijn
Responsável por removeNames e restoreNames.
● Implementar findfirst.
● Implementar findName.
● Tratar abstrações e aplicações.
● Testar conversões com variáveis livres e ligadas.
Entrega: conversão entre Term e NTerm.
Pessoa 3 — Substituição nameless
Shifting
Responsável pelas operações com índices.
● Completar shifting.
● Implementar subsN.
● Entender e testar os ajustes de índices.
● Verificar os casos com abstrações aninhadas.
Entrega: substituição correta em termos nameless.
Pessoa 4 — Avaliação e integração
Integração
Responsável por evalN e integração das partes.
● Implementar isValN.
● Completar evalN.
● Integrar parser, conversões e avaliação.
● Criar testes de ponta a ponta.
Entrega: fluxo completo funcionando.

opcao 2: 

1 – Parser	Implementar o lexer e a gramática Happy, definir Term no módulo do parser e disponibilizá-lo para importação.
2 – Conversão	Implementar removeNames, restoreNames, findfirst e findName, utilizando o Term importado e o NTerm.
3 – De Bruijn	Implementar shifting e subsN, incluindo todos os casos recursivos.
4 – Avaliação	Implementar isValN e evalN, garantindo a avaliação recursiva conforme a estratégia exigida.


