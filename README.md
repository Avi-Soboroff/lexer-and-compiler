# SmallC-compiler: Type Checker and Stack Machine Compiler

This class project is a robust, type-safe compiler and abstract stack machine built entirely from scratch in **OCaml**. This implements a fully automated front-end static type checker and a backend structural code generator that compiles a structured subset of the C language (**SmallC**) into stack-machine assembly instructions.

Key Features
- Implements a type inference and rule-checking engine using variable and functional environments to detect semantic       mismatch exceptions, control-flow guard violations, and out-of-scope errors before evaluation.
- Uses OCaml's List library to transform nested recursive Abstract Syntax Trees (ASTs) into efficient, flattened execution paths. 
- Dynamically analyzes loop environments to auto-declare implicit iterator bounds or safely enforce explicit external types.

# How files are processed
1. Lexing and Parsing: Tokenizes incoming raw strings and groups statements into clean OCaml types (`expr`, `stmt`, `defn`).
2. Type Checking: Enforces structural rules ensuring conditional guards are strictly boolean, ranges map to integers, and functions match parameter configurations.
3. Instruction Generation: Post-order traverses the type-checked AST to generate stack code optimized for stack discipline (leaving exactly one item on top of the stack per sub-expression).
