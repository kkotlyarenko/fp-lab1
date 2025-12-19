# Лабораторная работа №1

Студент: **Котляренко Кирилл Андреевич**  
Группа: **P3309**
Вариант: **8/22**

## Задачи

Решить задачи проекта Эйлер из варианта лабораторной:
- **Task 8** — максимальное произведение 13 соседних цифр в 1000-значном числе.
- **Task 22** — суммарный score имён из `names.txt`

Для каждой задачи реализованы несколько вариантов решения в OCaml:
- рекурсия (не хвостовая);
- хвостовая рекурсия;
- модульный конвейер `map`/`fold`/`filter` (где применимо);
- императивные циклы `for`;
- ленивый вариант через `Seq`.

## Структура репозитория

- [bin/](bin/) — точка входа приложения
  - [bin/main.ml](bin/main.ml) — запуск и печать результатов для Task 8 и Task 22
- [lib/](lib/) — библиотечная часть
  - [lib/euler8.ml](lib/euler8.ml) — решения задачи Euler #8
  - [lib/euler22.ml](lib/euler22.ml) — решения задачи Euler #22
  - [lib/util.ml](lib/util.ml) — вспомогательные функции (`digits_of_string`, окна/свёртки)
  - [lib/data_euler8.ml](lib/data_euler8.ml) — 1000-значное число (как строка)
  - [lib/data_names.ml](lib/data_names.ml) — чтение и парсинг `names.txt`
- [test/](test/) — тесты
  - [test/test_euler8.ml](test/test_euler8.ml)
  - [test/test_euler22.ml](test/test_euler22.ml)
- [names.txt](names.txt) — входные данные для Euler #22

## Сборка и запуск

Из корня репозитория:

- Сборка:
  - `dune build`

- Запуск приложения (печатает ответы всех реализаций для обеих задач):
  - `dune exec fp-lab1`

### Примечание про names.txt

Модуль [lib/data_names.ml](lib/data_names.ml) ищет файл `names.txt` так:
1) если задана переменная окружения `NAMES_TXT_PATH` и файл существует — используется она;
2) иначе файл ищется в текущей директории и её родителях.

## Ключевые элементы реализации

- **Task 8** ([lib/euler8.ml](lib/euler8.ml)):
  - `max_product_rec` — не хвостовая рекурсия;
  - `max_product_tail` — хвостовая рекурсия + «скользящее окно» по массиву;
  - `max_product_modular` — конвейер `windows -> map(prod) -> fold(max)`;
  - `max_product_loops` — два цикла `for` по индексам;
  - `max_product_seq` — ленивый проход по индексам через `Seq`.

  Пример модульного конвейера (окна → произведение → максимум):

  ```ocaml
  let max_product_modular (k:int) (digits:int list) : int =
    digits
    |> windows k
    |> List.map prod_list
    |> List.fold_left max 0
  ```

  Пример хвостовой рекурсии со «скользящим окном» (сброс на нуле):

  ```ocaml
  let max_product_tail (k:int) (digits:int array) : int =
    let n = Array.length digits in
    let rec shrink start i prod =
      if i - start + 1 > k then shrink (start + 1) i (prod / digits.(start))
      else (start, prod)
    in
    let rec go i start prod best =
      if i = n || k = 0 then best
      else
        let d = digits.(i) in
        if d = 0 then go (i + 1) (i + 1) 1 best
        else
          let prod' = prod * d in
          let start', prod'' = shrink start i prod' in
          let best' = if i - start' + 1 = k then max best prod'' else best in
          go (i + 1) start' prod'' best'
    in
    go 0 0 1 0
  ```

  Ленивый вариант на `Seq` (перебор индексов + `fold_left`):

  ```ocaml
  let max_product_seq (k:int) (digits:int list) : int =
    let module S = Seq in
    let arr = Array.of_list digits in
    let n = Array.length arr in
    S.ints 0
    |> S.take (n - k + 1)
    |> S.map (fun i ->
         let p = ref 1 and z = ref false in
         for j = 0 to k - 1 do
           if arr.(i+j) = 0 then z := true else p := !p * arr.(i+j)
         done;
         if !z then 0 else !p)
    |> S.fold_left max 0
  ```

- **Task 22** ([lib/euler22.ml](lib/euler22.ml)):
  - `name_value` — вычисление «веса» имени (A=1..Z=26);
  - `sorted` — сортировка имён;
  - `total_score_*` — варианты реализации: рекурсивная, хвостовая, `mapi+fold`, циклы, `Seq`.

  Вычисление «веса» имени (игнорируются не-буквы, регистр нормализуется):

  ```ocaml
  let name_value (name : string) : int =
    let total = ref 0 in
    for i = 0 to String.length name - 1 do
      let c = Char.uppercase_ascii name.[i] in
      if c >= 'A' && c <= 'Z' then
        total := !total + (Char.code c - Char.code 'A' + 1)
    done;
    !total
  ```

  Пример “модульного” подсчёта (сортировка → `mapi` → `fold_left`):

  ```ocaml
  let total_score_modular (names : string list) : int =
    names
    |> List.sort String.compare
    |> List.mapi (fun i name -> (i + 1) * name_value name)
    |> List.fold_left ( + ) 0
  ```

- Вспомогательные функции ([lib/util.ml](lib/util.ml)):
  - `digits_of_string` — преобразование строки с цифрами в список цифр;
  - `windows` — генерация всех окон фиксированной длины по списку;
  - `prod_list` — произведение элементов списка.

  Парсинг цифр из строки (прочие символы пропускаются):

  ```ocaml
  let digits_of_string (s : string) : int list =
    let n = String.length s in
    let rec loop acc i =
      if i = n then List.rev acc
      else
        match s.[i] with
        | '0' .. '9' as c -> loop (int_of_char c - int_of_char '0' :: acc) (i+1)
        | _ -> loop acc (i+1)
    in
    loop [] 0
  ```

  Генерация окон фиксированной длины по списку:

  ```ocaml
  let windows (k : int) (xs : 'a list) : 'a list list =
    let rec take k xs =
      if k = 0 then []
      else match xs with [] -> [] | h::t -> h :: take (k-1) t
    in
    let rec drop k xs =
      if k = 0 then xs
      else match xs with [] -> [] | _::t -> drop (k-1) t
    in
    let rec go acc ys =
      match ys with
      | [] -> List.rev acc
      | _ ->
          let win = take k ys in
          if List.length win < k then List.rev acc
          else go (win :: acc) (drop 1 ys)
    in
    go [] xs
  ```

## Пример использования

Команда:

- `dune exec fp-lab1`

Пример вывода:

```
Euler #8 (k=13)
  rec:     23514624000
  tail:    23514624000
  modular: 23514624000
  loops:   23514624000
  seq:     23514624000

Euler #22
  rec:     871198282
  tail:    871198282
  modular: 871198282
  loops:   871198282
  seq:     871198282
```

## Тестирование

Тесты проверяют, что все реализации для каждой задачи дают известный правильный ответ:
- Euler #8: `23514624000`
- Euler #22: `871198282`

Команды:
- `dune runtest`

Также можно напрямую запустить тестовые бинарники:
- `dune exec test/test_euler8.exe`
- `dune exec test/test_euler22.exe`

## Отчёт о запуске тестов

Запуск напрямую (stdout тестов):

```
$ dune exec test/test_euler8.exe
Euler #8: OK

$ dune exec test/test_euler22.exe
Euler #22: OK
```

`dune runtest` завершается успешно (код 0); в моём окружении stdout тестов не выводился, поэтому для отчёта приведён запуск тестовых исполняемых файлов.

## Выводы

- Закрепил базовые приёмы FP в OCaml: рекурсия/хвостовая рекурсия, `map`/`fold`, сопоставление с образцом.
- На примере одной задачи видно, как разные стили (чисто функциональный, модульный конвейер, императивный) влияют на читаемость и реализацию.
