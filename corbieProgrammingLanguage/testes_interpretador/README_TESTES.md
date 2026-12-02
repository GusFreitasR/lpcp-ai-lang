# Suíte inicial de testes do interpretador Corbie

Esta suíte foi montada a partir dos arquivos do repositório enviado, especialmente:
- `grammar/grammar.txt`
- `corbieProgrammingLanguage/Parser/Evaluator.hs`
- `corbieProgrammingLanguage/Parser/Program.hs`
- `problems/problem_1.pe` e `corbieProgrammingLanguage/quickSortV1.pe`

## Como executar

Na pasta `corbieProgrammingLanguage`, compile conforme o README do projeto (ou o comando atualizado usado pela equipe) e execute cada arquivo `.pe` com o executável do parser/interpreter.

Pelo `parser.hs` atual, o programa aceita um ou mais caminhos de arquivo:
```bash
./parser ../caminho/para/arquivo.pe
```

Exemplo para executar todos os casos (ajuste o caminho do executável conforme sua compilação):
```bash
for arquivo in ../testes_interpretador/*.pe; do
  echo "===== $arquivo ====="
  ./parser "$arquivo"
done
```

## Casos e resultados esperados

Os resultados abaixo são o conteúdo esperado na seção `=== Execution Output ===`.
A aplicação também imprime AST e tabela de símbolos antes da execução; essas partes não fazem parte do resultado esperado dos testes.

| Arquivo | O que verifica | Saída esperada |
|---|---|---|
| 01_arithmetic_precedence.pe | precedência de `*` sobre `+` | `14` |
| 02_parentheses.pe | precedência com parênteses | `20` |
| 03_power_right_associative.pe | potência associativa à direita | `512` |
| 04_float_arithmetic.pe | soma de floats | `4.75` |
| 05_variable_reassignment.pe | reatribuição de variável | `25` |
| 06_compound_assignments.pe | `+=`, `-=`, `*=`, `/=` | `6` |
| 07_if_else_true.pe | ramo verdadeiro do `if` | `aprovado` |
| 08_if_else_false.pe | ramo `else` | `reprovado` |
| 09_while_loop.pe | repetição com `while` | `1`, `2`, `3` (uma linha por valor) |
| 10_for_loop.pe | laço `for` tradicional | `10` |
| 11_for_in_list.pe | iteração sobre lista | `12` |
| 12_function_return.pe | chamada de função e retorno | `14` |
| 13_recursive_factorial.pe | recursão e retorno | `120` |
| 14_list_index_and_update.pe | leitura e alteração de índice | `10`, `99`, `30` |
| 15_list_slicing.pe | fatias de lista | `[20, 30, 40]`, `[10, 20]`, `[40, 50]` |
| 16_list_comprehension.pe | compreensão de lista com filtro | `[2, 4]` |
| 17_string_concat_and_conversion.pe | operador `cat` e `to_string` | `Corbie 2` |
| 18_builtin_len_split.pe | `len` e `split` | `12`, `3`, `[ana, bia, caio]` |
| 19_builtin_conversions.pe | `to_int`, `to_float`, `to_bool` | `42`, `3.5`, `true` |
| 20_dictionary_access.pe | dicionário, indexação e `in` | `Lia`, `20`, `true` |
| 21_matrix_zeros_ones.pe | criação de matrizes | `[[0, 0, 0], [0, 0, 0]]`, `[[1, 1], [1, 1]]` |
| 22_matrix_reshape_dot.pe | reshape e produto matriz-vetor | `[[1, 2], [3, 4]]`, `[50, 110]` |
| 90_runtime_division_by_zero.pe | erro de divisão por zero | `Runtime error: division by zero` |
| 91_runtime_index_out_of_bounds.pe | índice fora dos limites | erro de execução indicando índice `5` fora do limite de tamanho `2` |
| 92_runtime_invalid_conversion.pe | conversão inválida | erro de execução indicando que `"nao_e_numero"` não pode ser convertido para `int` |

## Observações importantes

- Os casos `90` a `92` são testes negativos: o programa deve ser analisado/aceito até chegar à execução e então produzir um erro de runtime controlado, sem encerrar com uma exceção inesperada.
- O `input()` não foi incluído nesta primeira bateria automática porque depende de entrada pelo terminal. Ele merece um teste manual separado, fornecendo valores conhecidos.
- Os testes verificam o comportamento do interpretador, não apenas se o arquivo passa pelo parser: cada caso tem uma saída ou erro de execução esperado.
- Esta suíte é inicial. Como não foi possível compilar/executar Haskell neste ambiente (não há `ghc`/`alex` instalados), os arquivos foram conferidos estaticamente contra a gramática e o código-fonte; rode-os no ambiente do projeto e ajuste qualquer divergência observada.
