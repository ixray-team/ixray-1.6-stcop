# Документация IX-Ray Platform

> [!IMPORTANT]
> **Статус**: Поддерживается<br>
> **Минимальная версия**: зависит от возможности

## Обзор

Справочник описывает возможности ветки `default`. Сверяйте платформу, рендерер и версию на странице нужной возможности. У возможностей из `default`, впервые описанных в этом обновлении, указана версия 1.4.

## Разделы

| Задача | Страницы |
| --- | --- |
| Установить движок или мод | [Установка](getting-started.md), [аддоны](../addon-system/general-information.md) |
| Настроить запуск | [engine_external.ltx](engine-extension-configuration.md), [ключи запуска](launch-keys.md), [консоль](console-commands.md) |
| Посмотреть готовые примеры конфигов | [Настройка LTX и DLTX](../configs/ltx-examples.md), [Настройка интерфейса через XML](../configs/xml-examples.md) |
| Подключить или переопределить конфиг | [DLTX](../configs/dltx.md), [XMLOverride](../configs/xml-override.md), [маски файлов](../configs/group-file-connection-using-masks.md) |
| Написать скрипт | [Вызов Lua-функций в LTX-логике](../configs/logic-script-functions.md), [Lua API](../scripting/new-functions.md), [LTX, кости, броня и UI](../scripting/runtime-exports.md), [callbacks](../scripting/lua-callbacks.md), [IXR Framework](../scripting/ixr-framework/general-info.md) |
| Настроить интерфейс | [Виджеты и XML](../interface/general-information.md), [профили прокрутки](../interface/scrollbar-profiles.md), [контекстный HUD](../interface/hud-display-options.md) |
| Настроить игровой контент | [Оружие](../weapon-system/weapon-classes.md), [настройки оружия](../weapon-system/weapon-config-options.md), [транспорт](../gameplay/general/transport.md), [экипировка](../gameplay/equipment/general-information.md) |
| Настроить графику | [Глобальные опции шейдеров](../graphics/shader-options.md), [THM override](../graphics/thm-override.md), [PBR](../graphics/pbr.md) |
| Собрать ресурсы | [SDK](../editors/ixr-sdk.md), [компиляторы](../utilities/compilers.md), [компрессор](../utilities/compressor.md) |

## См. также

- [Правила оформления документации](../guidelines-contributions/documentation-rules-github-wiki.md)
- [Внутренняя документация движка и аудит](https://github.com/ixray-team/ixray-1.6-stcop/tree/default/docs/engine)
