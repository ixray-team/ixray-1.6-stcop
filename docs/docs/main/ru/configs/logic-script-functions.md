# Вызов скриптовых функций в LTX-логике

> [!IMPORTANT]
> **Статус**: Поддерживается <br>
> **Минимальная версия**: 1.4

В LTX-логике можно вызывать функции-условия и функции-эффекты из любого Lua-неймспейса, указывая имя в формате `namespace.function`. Регистрировать такие функции в `xr_conditions.script` или `xr_effects.script` не требуется.

Например, для функций из файла `my_logic.script` используется неймспейс `my_logic`.

## Функция-условие

Вызов `my_logic.check_condition` для перехода в другую секцию логики:

```ini
[walker@start]
on_info = {=my_logic.check_condition()} walker@next
```

## Функция-эффект

Вызов `my_logic.apply_effect` при переходе в другую секцию логики:

```ini
[walker@start]
on_info = {+some_info} walker@next %=my_logic.apply_effect()%
```
