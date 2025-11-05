# Lab3 - Обробка тексту підручника

### Типи даних
- `Symbol` - символ (Char)
- `Word` - слово (String)
- `Sentence` - речення ([Word])
- `Delimiter` - розділовий знак (Char)

### Збірка проекту
```bash
cabal build
```

### Запуск програми
```bash
cabal run lab3 /шлях/до/вашого/файлу.txt
```

### Тестування
```bash
cabal test
```

### Ручне тестування з прикладами
```bash
cabal run lab3 test_error.txt

cabal run lab3 test_multiple.txt

cabal run lab3 test_single.txt
```

