Tá, então a gente vai ter o eval nameless, terminar todas essas definições aqui, tá?Aí a gente vai ter o eval recursivo. O eval em todos os outros casos na avaliação nameless, e aí a gente vai ter o eval recursivo, que aqui esse eval aplica um passo de avaliação. Então aqui a gente vai ter um eval nameless rec. 

É passado o parser, aqui vocês vão ter um import parser.  Então vocês vão importar o parser aqui. Esse tipo de dado aqui, ó, ele vai estar lá no parser, então ele vai ter que sair daqui, tá? Então vocês vão ter que colar as coisas, fazer o parser, importar o parser, e aqui nesse arquivo vocês vão ter que fazer isso aqui funcionar de maneira recursiva, certo? Esse eval nameless aqui, ele tem que ir aplicando a função de avaliação recursivamente até que o termo esteja na sua forma normal.

Aqui no Tlam ela não vai estar ali no parser. Só que o que que ela vai fazer? O getContents, ele lê da entrada padrão do Haskell. O que que ela tá fazendo na minha função main? Ela tá fazendo um lexer, fazendo um parser e imprimindo. O que que ela vai ter que fazer na real, a função main, la vai ter que fazer é O lexere e o parser. Depois disso, ela vai ter que fazer um remove names. Depois do removeNames, ela vai fazer um eval Nameless Rec. E depois do eval Name less , ela vai fazer um restore names. 

Basicamente, a nossa função main vai ter que fazer tudo isso aqui: Ela vai ter que passar o lexer, fazer o parser, remover os nomes, fazer o eval recursivo na avaliação nameless , fazer um restore names  e imprimir. 

Então o que que ela faz? Ela faz o parser inteiro, Tira os nomes, coloca pra sua representação interna de distância estática, aplica a avaliação, restore names. Certo? 

Então, o que que vocês vão ter que arrumar aqui, ó? No pra funcionar essa o ponto é a composição de funções em haskell. Então, isso, esse termo, toda essa função que é uma função grandona que vai receber o que é o plano inicialmente.
 No removeNames e no restoreNames aqui no código, agora eu vi que eu passei o contexto de nomes gama como parâmetro da função. Eu não quero ele aqui, tá? Eu quero que vocês usem o gama como variável global.  E vocês vão usar sempre o mesmo gama.

 Então o tipo certo é remove names, Term e n. A mesma coisa com os restore names. Senão não vai funcionar essa composição de funções aqui que eu fiz ali no main. Então, pra funcionar os tipos, olha só, no ponto é composição de função. Então, a entrada dessa função tem que ser o retorno do parser lam. A entrada dessa tem que ser o retorno do removeNames. A entrada dessa tem que ser o retorno. E então eu quero que o gama vocês usem como variável global. Vocês coloquem o gama ali que nem eu tava fazendo aqui, ó, gama 1. E aí vocês façam assim, vocês não passem o gama aqui, e vocês chamem o gama 1 no próprio na própria função. 
Então tem que arrumar todas essas coisinhas. É isso o trabalho, é isso que vocês têm que fazer. Então tudo funcionando juntos.

 O que que eu vou passar para vocês? Eu vou passar alguns testes de arquivos que têm termos lambda na sintaxe concreta, certo? E aí vocês têm que avaliar esses termos, é só isso. 

