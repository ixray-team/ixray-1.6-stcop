# Вызов Lua-функций в LTX-логике

> [!IMPORTANT]
> **Статус**: Поддерживается<br>
> **Минимальная версия**: 1.4

## Обзор

В ЗП и ЧН логика LTX может вызывать условия и эффекты из других Lua-скриптов. Укажите имя файла без расширения и имя функции через точку. Например, для файла `scripts/my_logic.script` используйте `my_logic.check_condition()`. Регистрировать функцию в `xr_conditions.script` или `xr_effects.script` не нужно.

Без префикса логика ищет условия в `xr_conditions`, а эффекты в `xr_effects`. В комплектных скриптах ТЧ и CoC доступен только этот способ.

## Синтаксис

Определите обе функции в `my_logic.script`. Они должны быть доступны за пределами файла.

```lua
function check_condition(actor, npc)
    return actor:has_info("some_info")
end

function apply_effect(actor, npc)
    actor:give_info_portion("walker_started")
end
```

### Условие

```ini
[walker@start]
on_info = {=my_logic.check_condition()} walker@next
```

Переход в `walker@next` произойдёт, когда функция вернёт `true`. В примере для этого у актёра должна быть инфопорция `some_info`.

### Эффект

```ini
[walker@start]
on_info = {+some_info} walker@next %=my_logic.apply_effect()%
```

В этом варианте условие проверяется в LTX. При переходе функция выдаёт актёру инфопорцию `walker_started`.

## См. также

- [Настройка LTX и DLTX](ltx-examples.md)
