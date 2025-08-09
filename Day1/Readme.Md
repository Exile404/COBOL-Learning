## Learning COBOL

### Day1:
- Set up a clean toolchain (WSL + GnuCOBOL + VS Code Remote-WSL).
- Wrote and ran COBOL in free format.

- Learned program structure (DIVISIONS, PROGRAM-ID), statements (DISPLAY, ACCEPT, COMPUTE), and punctuation (periods matter).

- Mastered key data declarations:

     - Text: PIC X(n)

    - Numeric with implied decimals: PIC 9(...)V99

    - Edited display fields: PIC ZZ,ZZ9.99

    - Defaults: VALUE ...

- Converted text input to numbers with FUNCTION NUMVAL.

- Used arrays with OCCURS, loops with PERFORM VARYING, and searches:

    - Linear SEARCH

    - Binary SEARCH ALL (with sorted table + ASCENDING KEY)