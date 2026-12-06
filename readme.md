# Exemplos de Compiladores

Este repositório contém as atividades da segunda unidade da disciplina de Compiladores e Paradigmas, sobre análise léxica e análise sintática descendente.

Requer `gfortran`.

## Atividades

### Análise léxica (`Analise_lexica/`)

Reconhecimento de listas de autores com expressão regular POSIX (`regcomp`/`regexec` da libc). Só roda em Linux ou WSL.

```
cd Analise_lexica
gfortran teste.f90 -o regex_autores
./regex_autores
```

### Análise sintática descendente (`analise_sintatica_descendente/`)

Analisador sintático descendente recursivo LL(1) para a gramática S, S', A, B, B', C.

```
cd analise_sintatica_descendente
gfortran -o analisador analisador.f90
./analisador "a[c:c][c]"
```

Sem argumento, roda os 7 casos de teste embutidos.
