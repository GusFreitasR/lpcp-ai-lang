import contextlib
import io
import os
import sys

# Importa o motor (scanner, parser semantico e avaliador) silenciando os prints da suite base
_import_buf = io.StringIO()
with contextlib.redirect_stdout(_import_buf):
    import test_grammar as tg


passed = 0
failed = 0


def run_source(code, inputs=None):
    toks = tg.scan(code)
    tg.check_lexical_errors(toks)
    parser = tg.Parser(toks)
    ast = parser.parse_program()
    ev = tg.Evaluator(inputs=list(inputs or []))
    return ev.execute_program(ast)


def run_file(path, inputs=None):
    with open(path, "r", encoding="utf-8") as f:
        return run_source(f.read(), inputs=inputs)


def check_case(name, fn):
    global passed, failed
    try:
        fn()
        passed += 1
        print(f"  [PASS] {name}")
    except Exception as exc:
        failed += 1
        print(f"  [FAIL] {name} -> {type(exc).__name__}: {exc}")


def expect_semantic_error(name, code, expected_substr=None):
    def _run():
        toks = tg.scan(code)
        tg.check_lexical_errors(toks)
        try:
            tg.Parser(toks).parse_program()
        except tg.SemanticError as err:
            if expected_substr and expected_substr not in str(err):
                raise AssertionError(f"Expected '{expected_substr}' in SemanticError, got: {err}")
            return
        raise AssertionError("Expected SemanticError, but parsing/semantic analysis succeeded")

    check_case(name, _run)


def expect_runtime_error(name, code, inputs=None, expected_substr=None):
    def _run():
        toks = tg.scan(code)
        tg.check_lexical_errors(toks)
        ast = tg.Parser(toks).parse_program()
        try:
            tg.Evaluator(inputs=list(inputs or [])).execute_program(ast)
        except tg.RuntimeEvalError as err:
            if expected_substr and expected_substr not in str(err):
                raise AssertionError(f"Expected '{expected_substr}' in RuntimeEvalError, got: {err}")
            return
        raise AssertionError("Expected RuntimeEvalError, but execution succeeded")

    check_case(name, _run)


def expect_file_output(name, path, inputs, expected_lines, show_output=False):
    def _run():
        out = run_file(path, inputs=inputs)
        if show_output:
            print(f"    -> Saida ({path}, entrada={inputs}):")
            for line in out:
                print(f"       {line}")
        assert out == expected_lines, f"\n  Esperado: {expected_lines}\n  Obtido:   {out}"

    check_case(name, _run)


def expect_source_output(name, code, expected_lines, inputs=None):
    def _run():
        out = run_source(code, inputs=inputs)
        assert out == expected_lines, f"\n  Esperado: {expected_lines}\n  Obtido:   {out}"

    check_case(name, _run)


def main():
    print("=" * 72)
    print("SUITE CRIATIVA DE TESTES: PROBLEMAS 1..6 (_2) + LINGUAGEM CORBIE")
    print("=" * 72)

    # ------------------------------------------------------------------
    # SECAO 1: Problema 1 + Aritmetica, Precedencia e Constantes
    # ------------------------------------------------------------------
    print("\n--- Secao 1: Problema 1 (Aritmetica, Precedencia e Constantes) ---")
    expect_file_output(
        "P1.1 Execucao padrao de problem_1_2.pe",
        "problems/problem_1_2.pe",
        [],
        ["Resultado de x^2 - y + c = 15.0"],
        show_output=True,
    )
    expect_source_output(
        "P1.2 Expressao com zeros (0.0 ^ 2 - 0.0 + 0)",
        'const x = 0.0; const y = 0.0; const c = 0; print(x ^ 2 - y + c);',
        ["0.0"],
    )
    expect_source_output(
        "P1.3 Precedencia unario '-' vs '^' (-3.5 ^ 2 vs -(3.5 ^ 2))",
        "print(-3.5 ^ 2); print(-(3.5 ^ 2));",
        ["12.25", "-12.25"],
    )
    expect_source_output(
        "P1.4 Associatividade a direita de '^' e '**'",
        "print(2 ^ 3 ^ 2); print(2 ** 3 ** 2);",
        ["512", "512"],
    )
    expect_source_output(
        "P1.5 Expoente negativo promove int para float (2 ^ -3)",
        "print(2 ^ -3);",
        ["0.125"],
    )
    expect_semantic_error(
        "P1.6 Reatribuicao em const bloqueada semanticamente",
        "const x = 3.5; x = 1.0;",
        "cannot assign to constant",
    )

    # ------------------------------------------------------------------
    # SECAO 2: Problema 2 (Faixas e Limites)
    # ------------------------------------------------------------------
    print("\n--- Secao 2: Problema 2 (Faixas e Limites) ---")
    expect_file_output(
        "P2.1 Caso padrao [10, 30, 60, 80, -1]",
        "problems/problem_2_2.pe",
        ["10", "30", "60", "80", "-1"],
        ["[0, 25]: 1", "[26, 50]: 1", "[51, 75]: 1", "[76, 100]: 1"],
        show_output=True,
    )
    expect_file_output(
        "P2.2 Fronteiras exatas inclusivas e parada com negativo decimal (-0.01)",
        "problems/problem_2_2.pe",
        ["0", "25", "26", "50", "51", "75", "76", "100", "-0.01"],
        ["[0, 25]: 2", "[26, 50]: 2", "[51, 75]: 2", "[76, 100]: 2"],
    )
    expect_file_output(
        "P2.3 Lacunas decimais entre faixas e valores acima de 100",
        "problems/problem_2_2.pe",
        ["25.5", "50.1", "75.9", "100.1", "9999", "-5"],
        ["[0, 25]: 0", "[26, 50]: 0", "[51, 75]: 0", "[76, 100]: 0"],
    )
    expect_file_output(
        "P2.4 Entrada vazia imediata (negativo na primeira leitura)",
        "problems/problem_2_2.pe",
        ["-1"],
        ["[0, 25]: 0", "[26, 50]: 0", "[51, 75]: 0", "[76, 100]: 0"],
    )
    expect_file_output(
        "P2.5 Duplicatas e floats exatos nos extremos",
        "problems/problem_2_2.pe",
        ["0", "0", "0", "12.5", "25.0", "100.0", "100", "-99"],
        ["[0, 25]: 5", "[26, 50]: 0", "[51, 75]: 0", "[76, 100]: 2"],
    )
    stress_inputs = (
        [str(i) for i in range(0, 10)]
        + [str(i) for i in range(26, 36)]
        + [str(i) for i in range(51, 61)]
        + [str(i) for i in range(76, 86)]
        + ["101", "150", "200", "300", "400", "-1"]
    )
    expect_file_output(
        "P2.6 Estresse com 45 leituras (10 por faixa + 5 acima de 100)",
        "problems/problem_2_2.pe",
        stress_inputs,
        ["[0, 25]: 10", "[26, 50]: 10", "[51, 75]: 10", "[76, 100]: 10"],
    )

    # ------------------------------------------------------------------
    # SECAO 3: Problema 3 (Matrizes: @, zeros, [i, j])
    # ------------------------------------------------------------------
    print("\n--- Secao 3: Problema 3 (Matrizes: @, zeros, [i, j]) ---")
    expect_file_output(
        "P3.1 Matrizes quadradas 2x2 (soma e produto)",
        "problems/problem_3_2.pe",
        ["2 2", "1 2", "3 4", "2 2", "5 6", "7 8"],
        ["Soma:", "[[6.0, 8.0], [10.0, 12.0]]", "Produto:", "[[19.0, 22.0], [43.0, 50.0]]"],
        show_output=True,
    )
    expect_file_output(
        "P3.2 Retangulares (2x3) e (3x2): soma impossivel, produto 2x2",
        "problems/problem_3_2.pe",
        ["2 3", "1 2 3", "4 5 6", "3 2", "7 8", "9 10", "11 12"],
        [
            "Impossivel somar: as matrizes tem dimensoes diferentes.",
            "Produto:",
            "[[58.0, 64.0], [139.0, 154.0]]",
        ],
    )
    expect_file_output(
        "P3.3 Retangulares (2x3) e (2x3): soma 2x3, produto impossivel",
        "problems/problem_3_2.pe",
        ["2 3", "1 0 -1", "2 3 4", "2 3", "5 6 7", "-2 -3 -4"],
        [
            "Soma:",
            "[[6.0, 6.0, 6.0], [0.0, 0.0, 0.0]]",
            "Impossivel multiplicar: colunas de A diferente de linhas de B.",
        ],
    )
    expect_file_output(
        "P3.4 Totalmente incompativeis (2x2) e (3x2)",
        "problems/problem_3_2.pe",
        ["2 2", "1 2", "3 4", "3 2", "5 6", "7 8", "9 10"],
        [
            "Impossivel somar: as matrizes tem dimensoes diferentes.",
            "Impossivel multiplicar: colunas de A diferente de linhas de B.",
        ],
    )
    expect_file_output(
        "P3.5 Propriedade da identidade 3x3 (A @ I == A)",
        "problems/problem_3_2.pe",
        ["3 3", "2 5 1", "0 -3 4", "7 8 9", "3 3", "1 0 0", "0 1 0", "0 0 1"],
        [
            "Soma:",
            "[[3.0, 5.0, 1.0], [0.0, -2.0, 4.0], [7.0, 8.0, 10.0]]",
            "Produto:",
            "[[2.0, 5.0, 1.0], [0.0, -3.0, 4.0], [7.0, 8.0, 9.0]]",
        ],
    )
    expect_file_output(
        "P3.6 Matrizes 1x1 com negativos e decimais",
        "problems/problem_3_2.pe",
        ["1 1", "-2.5", "1 1", "4.0"],
        ["Soma:", "[[1.5]]", "Produto:", "[[-10.0]]"],
    )
    expect_file_output(
        "P3.7 Vetor linha 1x3 @ vetor coluna 3x1 (produto escalar 1x1)",
        "problems/problem_3_2.pe",
        ["1 3", "1 2 3", "3 1", "4", "5", "6"],
        ["Impossivel somar: as matrizes tem dimensoes diferentes.", "Produto:", "[[32.0]]"],
    )
    expect_file_output(
        "P3.8 Vetor coluna 3x1 @ vetor linha 1x3 (produto externo 3x3)",
        "problems/problem_3_2.pe",
        ["3 1", "1", "2", "3", "1 3", "4 5 6"],
        [
            "Impossivel somar: as matrizes tem dimensoes diferentes.",
            "Produto:",
            "[[4.0, 5.0, 6.0], [8.0, 10.0, 12.0], [12.0, 15.0, 18.0]]",
        ],
    )
    expect_file_output(
        "P3.9 Cancelamento aditivo A + (-A) == matriz nula",
        "problems/problem_3_2.pe",
        ["2 2", "1.5 -2.5", "3.0 -4.0", "2 2", "-1.5 2.5", "-3.0 4.0"],
        ["Soma:", "[[0.0, 0.0], [0.0, 0.0]]", "Produto:", "[[5.25, -6.25], [7.5, -8.5]]"],
    )
    expect_file_output(
        "P3.10 Matrizes vazias (0x0) tratadas sem erro de runtime",
        "problems/problem_3_2.pe",
        ["0 0", "0 0"],
        [
            "Impossivel somar: as matrizes tem dimensoes diferentes.",
            "Impossivel multiplicar: colunas de A diferente de linhas de B.",
        ],
    )

    # ------------------------------------------------------------------
    # SECAO 4: Problema 4 (Racionais com TDict e ==)
    # ------------------------------------------------------------------
    print("\n--- Secao 4: Problema 4 (Racionais com TDict e '==') ---")
    expect_file_output(
        "P4.1 Execucao padrao de problem_4_2.pe",
        "problems/problem_4_2.pe",
        [],
        [
            'p = 1/2: {"numerador": 1, "denominador": 2}',
            'q = 3/4: {"numerador": 3, "denominador": 4}',
            'r = 2/4: {"numerador": 1, "denominador": 2}',
            "p == q?: false",
            "p == r?: true",
            'p + q: {"numerador": 5, "denominador": 4}',
            '-p: {"numerador": -1, "denominador": 2}',
            'p - q: {"numerador": -1, "denominador": 4}',
            'p * q: {"numerador": 3, "denominador": 8}',
            'inverso de q: {"numerador": 4, "denominador": 3}',
            'p / q: {"numerador": 2, "denominador": 3}',
        ],
        show_output=True,
    )

    with open("problems/problem_4_2.pe", "r", encoding="utf-8") as f:
        p4_src = f.read()
    p4_defs = p4_src.split("p = criar_racional(1, 2);")[0]

    p4_algebra_code = p4_defs + """
p = criar_racional(1, 2);
q = criar_racional(3, 4);
s = criar_racional(-2, 5);
zero = criar_racional(0, 1);
um = criar_racional(1, 1);

print(criar_racional(2, -4) == criar_racional(-1, 2));
print(criar_racional(-6, -9) == criar_racional(2, 3));
print(criar_racional(0, 5) == criar_racional(0, -7));
print(somar(p, negar(p)) == zero);
print(multiplicar(q, inverter(q)) == um);
print(dividir(q, q) == um);
print(somar(p, q) == somar(q, p));
print(multiplicar(p, q) == multiplicar(q, p));
print(somar(somar(p, q), s) == somar(p, somar(q, s)));
print(multiplicar(p, somar(q, s)) == somar(multiplicar(p, q), multiplicar(p, s)));
print(criar_racional(123456, 789012));

criar_racional(5, 0);
inverter(criar_racional(0, 3));
dividir(p, zero);
"""
    expect_source_output(
        "P4.2 Propriedades algebricas (normalizacao, identidade, comut/assoc/distrib) e erros controlados",
        p4_algebra_code,
        [
            "true",
            "true",
            "true",
            "true",
            "true",
            "true",
            "true",
            "true",
            "true",
            "true",
            '{"numerador": 10288, "denominador": 65751}',
            "Erro: denominador igual a zero",
            "Erro: inverso de zero",
            "Erro: divisao por zero",
        ],
    )

    # ------------------------------------------------------------------
    # SECAO 5: Problema 5 (MDC por referencia)
    # ------------------------------------------------------------------
    print("\n--- Secao 5: Problema 5 (MDC por referencia) ---")
    p5_cases = [
        ("P5.1 Classico (48, 18)", ["48", "18"], "MDC = 6", True),
        ("P5.2 Ordem invertida (18, 48)", ["18", "48"], "MDC = 6", False),
        ("P5.3 Coprimos (17, 31)", ["17", "31"], "MDC = 1", False),
        ("P5.4 Multiplo exato (100, 25)", ["100", "25"], "MDC = 25", False),
        ("P5.5 Iguais (42, 42)", ["42", "42"], "MDC = 42", False),
        ("P5.6 Zero a direita (27, 0)", ["27", "0"], "MDC = 27", False),
        ("P5.7 Zero a esquerda (0, 27)", ["0", "27"], "MDC = 27", False),
        ("P5.8 Ambos zero (0, 0)", ["0", "0"], "MDC = 0", False),
        ("P5.9 Negativo a esquerda (-48, 18)", ["-48", "18"], "MDC = 6", False),
        ("P5.10 Negativo a direita (48, -18)", ["48", "-18"], "MDC = 6", False),
        ("P5.11 Ambos negativos (-48, -18)", ["-48", "-18"], "MDC = 6", False),
        ("P5.12 Negativo com zero (-7, 0)", ["-7", "0"], "MDC = 7", False),
        ("P5.13 Pior caso Fibonacci (144, 89)", ["144", "89"], "MDC = 1", False),
        ("P5.14 Pior caso Fibonacci grande (6765, 4181)", ["6765", "4181"], "MDC = 1", False),
        ("P5.15 Grandes (1071, 462)", ["1071", "462"], "MDC = 21", False),
        ("P5.16 Grandes multiplos (1000000, 250000)", ["1000000", "250000"], "MDC = 250000", False),
    ]
    for title, inp, exp_line, show in p5_cases:
        expect_file_output(title, "problems/problem_5_2.pe", inp, [exp_line], show_output=show)

    # ------------------------------------------------------------------
    # SECAO 6: Problema 6 (BST com TDict e to_bool)
    # ------------------------------------------------------------------
    print("\n--- Secao 6: Problema 6 (BST com TDict e to_bool) ---")
    expect_file_output(
        "P6.1 Arvore balanceada padrao '10 5 15 3 7'",
        "problems/problem_6_2.pe",
        ["10 5 15 3 7"],
        [
            "Chave minima: 3 (nivel 2)",
            "Chave maxima: 15 (nivel 1)",
            "Arvore nivel a nivel:",
            "Nivel 0: [10]",
            "Nivel 1: [5, 15]",
            "Nivel 2: [3, 7]",
        ],
        show_output=True,
    )
    expect_file_output(
        "P6.2 Entrada vazia ''",
        "problems/problem_6_2.pe",
        [""],
        ["Sequencia vazia"],
    )
    expect_file_output(
        "P6.3 No unico '42'",
        "problems/problem_6_2.pe",
        ["42"],
        [
            "Chave minima: 42 (nivel 0)",
            "Chave maxima: 42 (nivel 0)",
            "Arvore nivel a nivel:",
            "Nivel 0: [42]",
        ],
    )
    expect_file_output(
        "P6.4 Degenerada a direita (crescente) '1 2 3 4 5'",
        "problems/problem_6_2.pe",
        ["1 2 3 4 5"],
        [
            "Chave minima: 1 (nivel 0)",
            "Chave maxima: 5 (nivel 4)",
            "Arvore nivel a nivel:",
            "Nivel 0: [1]",
            "Nivel 1: [2]",
            "Nivel 2: [3]",
            "Nivel 3: [4]",
            "Nivel 4: [5]",
        ],
    )
    expect_file_output(
        "P6.5 Degenerada a esquerda (decrescente) '5 4 3 2 1'",
        "problems/problem_6_2.pe",
        ["5 4 3 2 1"],
        [
            "Chave minima: 1 (nivel 4)",
            "Chave maxima: 5 (nivel 0)",
            "Arvore nivel a nivel:",
            "Nivel 0: [5]",
            "Nivel 1: [4]",
            "Nivel 2: [3]",
            "Nivel 3: [2]",
            "Nivel 4: [1]",
        ],
    )
    expect_file_output(
        "P6.6 Chaves duplicadas com contador de repeticoes '10 10 10'",
        "problems/problem_6_2.pe",
        ["10 10 10"],
        [
            "Chave minima: 10 (nivel 0, qtd 3)",
            "Chave maxima: 10 (nivel 0, qtd 3)",
            "Arvore nivel a nivel:",
            "Nivel 0: [10 (x3)]",
        ],
        show_output=True,
    )
    expect_file_output(
        "P6.7 Numeros negativos e arvore completa '0 -10 10 -20 -5 5 20'",
        "problems/problem_6_2.pe",
        ["0 -10 10 -20 -5 5 20"],
        [
            "Chave minima: -20 (nivel 2)",
            "Chave maxima: 20 (nivel 2)",
            "Arvore nivel a nivel:",
            "Nivel 0: [0]",
            "Nivel 1: [-10, 10]",
            "Nivel 2: [-20, -5, 5, 20]",
        ],
    )
    expect_file_output(
        "P6.8 Arvore zigue-zague '50 10 40 20 30'",
        "problems/problem_6_2.pe",
        ["50 10 40 20 30"],
        [
            "Chave minima: 10 (nivel 1)",
            "Chave maxima: 50 (nivel 0)",
            "Arvore nivel a nivel:",
            "Nivel 0: [50]",
            "Nivel 1: [10]",
            "Nivel 2: [40]",
            "Nivel 3: [20]",
            "Nivel 4: [30]",
        ],
    )
    expect_file_output(
        "P6.9 Arvore com repeticoes em varios niveis '10 5 15 10 5 3 7 15 15 3'",
        "problems/problem_6_2.pe",
        ["10 5 15 10 5 3 7 15 15 3"],
        [
            "Chave minima: 3 (nivel 2, qtd 2)",
            "Chave maxima: 15 (nivel 1, qtd 3)",
            "Arvore nivel a nivel:",
            "Nivel 0: [10 (x2)]",
            "Nivel 1: [5 (x2), 15 (x3)]",
            "Nivel 2: [3 (x2), 7]",
        ],
        show_output=True,
    )

    # ------------------------------------------------------------------
    # SECAO 7: Testes Criativos da Linguagem Corbie (Gramatica + Tipos)
    # ------------------------------------------------------------------
    print("\n--- Secao 7: Testes Criativos da Linguagem Corbie (Gramatica + Tipos) ---")
    expect_source_output(
        "C1 Mini camada linear de IA com reshape, ones, @ e dot",
        """
        X = reshape([1.0, 2.0, 3.0, 4.0], [2, 2]);
        W = ones(2, 2);
        Y = X @ W;
        print(Y);
        print(dot(Y[0], [1, 1]));
        """,
        ["[[3.0, 3.0], [7.0, 7.0]]", "6.0"],
    )
    expect_source_output(
        "C2 Enum com comparacao == e !=",
        """
        enum Status { Pendente, Treinando, Concluido }
        atual = Treinando;
        print(atual == Treinando);
        print(atual != Pendente);
        """,
        ["true", "true"],
    )
    expect_semantic_error(
        "C3 Rejeicao semantica de enum como indice de lista (TEnum nao e int)",
        """
        enum Lado { Esq, Dir }
        xs = [10, 20];
        v = xs[Esq];
        """,
        "index must be int",
    )
    expect_semantic_error(
        "C4 Rejeicao semantica de reatribuicao de membro de enum",
        """
        enum Cor { Verde, Azul }
        Verde = 99;
        """,
        "cannot assign to constant 'Verde'",
    )
    expect_source_output(
        "C5 Operador 'in' (string, list, dict), slicing e 'cat' em listas",
        """
        texto = "corbie-ai";
        lista = [10, 20, 30, 40];
        cfg = {"lr": 0.01, "epochs": 5};
        print("ai" in texto);
        print(30 in lista);
        print("lr" in cfg);
        print(lista[-2:] cat [50]);
        print(texto[1:6]);
        """,
        ["true", "true", "true", "[30, 40, 50]", "orbie"],
    )
    expect_source_output(
        "C6 Bloco model com escopo isolado e invocacao interna",
        """
        model Perceptron {
            pesos = [[2], [-1]];
            def forward(entrada) {
                return entrada @ pesos;
            }
            y1 = forward([[3, 1]]);
            y2 = forward([[1, 5]]);
            print(y1[0, 0] > 0);
            print(y2[0, 0] > 0);
        }
        """,
        ["true", "false"],
    )
    expect_semantic_error(
        "C7 Rejeicao semantica ao sobrescrever nome de model",
        "model Rede { w = 1; } Rede = 2;",
        "cannot assign to model 'Rede'",
    )
    expect_source_output(
        "C8 Closure capturando escopo externo + const encadeada",
        """
        const BASE = 10;
        const FATOR = BASE;
        def criar_escala(mult) {
            def aplicar(v) {
                return (v + FATOR) * mult;
            }
            return aplicar(5);
        }
        print(criar_escala(3));
        """,
        ["45"],
    )
    expect_semantic_error(
        "C9 Deteccao estatica de divisao por const zero encadeada",
        "const Z = 0; const Z2 = Z; x = 100 / Z2;",
        "division/modulo by zero",
    )
    expect_semantic_error(
        "C10 Retorno inconsistente em funcao (TInt vs TString)",
        'def ruim(flag) { if (flag) { return 1; } return "texto"; }',
        "inconsistent return types",
    )
    expect_semantic_error(
        "C11 Mismatch estatico de dimensao em '@'",
        "A = zeros(2, 3); B = ones(2, 3); C = A @ B;",
        "matrix dimension mismatch",
    )
    expect_semantic_error(
        "C12 Reshape com contagem incompativel de elementos",
        "M = reshape(zeros(2, 3), [4, 2]);",
        "cannot reshape matrix of size 6 into shape [4, 2]",
    )
    expect_runtime_error(
        "C13 Indice fora dos limites em runtime (RuntimeEvalError)",
        "xs = [1, 2, 3]; print(xs[10]);",
        expected_substr="out of bounds",
    )

    print("\n" + "=" * 72)
    print(f"RESUMO: {passed} aprovados, {failed} falharam (total: {passed + failed})")
    print("=" * 72)
    if failed > 0:
        sys.exit(1)


if __name__ == "__main__":
    main()
