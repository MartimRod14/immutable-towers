# 🏰 Immutable Towers

**Immutable Towers** is a functional [Tower Defense](https://en.wikipedia.org/wiki/Tower_defense) game developed in [Haskell](https://www.haskell.org/) as part of the *Laboratórios de Informática I* course at the **University of Minho** (academic year 2024/2025).

The objective of the game is to defend the player's base from waves of enemies by strategically placing towers that automatically attack enemies within their range.  
The project was built entirely using **pure functional programming principles**, focusing on recursion, immutable data structures, and the **Gloss** library for the graphical interface.

---

### 🎮 Gameplay Overview
- Enemies spawn from portals and attempt to reach the player’s base.  
- The player can purchase and place towers on valid terrain.  
- Towers automatically detect and shoot enemies within range.  
- Each defeated enemy grants credits, which can be used to buy more towers.  
- The game ends when the base’s health reaches zero or all enemies are destroyed.

---

### 🏆 Project Info 
**Grade:** 18 / 20  

## Executável

Pode compilar e executar o programa através dos comandos `build` e `run` do Cabal.

```bash
cabal run --verbose=0
```

## Interpretador

Para abrir o interpretador do Haskell (GHCi) com o projeto carregado, utilize o comando `repl` do Cabal

```bash
cabal repl
```

## Testes

O projecto utiliza a biblioteca [HUnit](https://hackage.haskell.org/package/HUnit) para fazer testes unitários.

Execute os testes com o comando `test` do Cabal e utilize a flag `--enable-coverage` para gerar um relatório de cobertura de testes.

```bash
cabal test --enable-coverage
```

Execute os exemplos da documentação como testes com a biblioteca
[`doctest`](https://hackage.haskell.org/package/doctest). Para instalar o
executavel utilize o comando `cabal install doctest`.

```bash
cabal repl --build-depends=QuickCheck,doctest --with-ghc=doctest --verbose=0
```

## Documentação

A documentação do projeto pode ser gerada recorrendo ao [Haddock](https://haskell-haddock.readthedocs.io/).

```bash
cabal haddock
```
