> [!IMPORTANT]
> **Статус**: Поддерживается <br>
> **Минимальная версия**: 1.4

# Патроны, оружие, режим огня

## Обзор

Блок оружия в `hud_states` (`maingame.xml` / `maingame_16.xml`) состоит из трёх частей:

| Часть | Узел XML | Что показывает |
| --- | --- | --- |
| Счётчик патронов | `static_ammo_adaptive` или старые `static_cur_ammo`, `static_fmj_ammo`… | Патроны в магазине и в запасе |
| Плашка | `static_wpn_icon` | Иконку патрона, его название или калибр |
| Режим огня | `static_fire_mode` | `1` / `2` / `3` / `A` текстом, подписью или иконкой |

Данные разделены так:

- **XML** задаёт только раскладку: где стоит виджет, какой шрифт, какой режим (`mode`).
- **LTX** хранит данные: классы патронов, подписи калибров, иконки режимов огня.
- **Консоль** позволяет игроку переопределить режим, заданный в XML.

## Быстрый старт

Раскладка:

```xml
<hud_states>
  <static_ammo_adaptive x="910" y="698" width="72" height="36" separator="/">
    <clip_text x="0" y="0" width="30" height="36">
      <text font="letterica18" align="r" vert_align="c"/>
    </clip_text>
    <total_text x="30" y="0" width="30" height="36">
      <text font="letterica16" align="l" vert_align="c"/>
    </total_text>
  </static_ammo_adaptive>

  <static_wpn_icon x="990" y="710" width="45" height="24" stretch="1" mode="caliber">
    <caliber_text x="-4" y="9" width="30" height="20">
      <text font="letterica16" align="r"/>
    </caliber_text>
    <caliber_icon x="30" y="10" width="10" height="13" stretch="1"/>
  </static_wpn_icon>

  <static_fire_mode x="899" y="707" width="14" height="17" stretch="1" mode="icon">
    <text font="letterica16" align="c" vert_align="c"/>
  </static_fire_mode>
</hud_states>
```

Данные (любой `mod_system_*.ltx`):

```ini
[hud_ammo_classes]
regular = hud_ammo_class_regular

[hud_ammo_class_regular]
svg = ui_ammo_caliber_icon_regular_hud.svg

[hud_fire_modes]
single = ui_inGame2_icon_fmode_single, ui_fire_mode_single
auto   = ui_inGame2_icon_fmode_auto, ui_fire_mode_auto

![ammo_9x18_fmj]
hud_ammo_class = regular
hud_label      = ui_hud_caliber_9x18
```

## Счётчик патронов

### Адаптивный счётчик

Включается наличием узла `static_ammo_adaptive`. Старые узлы счётчика (`static_cur_ammo`, `static_fmj_ammo`, `static_ap_ammo`, `static_third_ammo`, `static_grenade`) при этом скрываются.

| Атрибут / дочерний узел | Значение |
| --- | --- |
| `separator` | Разделитель перед запасом, по умолчанию `/`. Пустая строка убирает его |
| `clip_text` | Патроны в магазине (вместе с патроном в патроннике) |
| `total_text` | Запас патронов текущего типа |

Что выводится:

- **Оружие**: `30` и `/ 120`.
- **Подствольник**: гранаты в стволе и запас гранат.
- **Ручная граната**: `1` и количество гранат.
- **Бесконечные патроны**: `∞`.
- **Нож, бинокль, болт, детектор**: счётчик скрыт.

Запас можно показывать в магазинах вместо патронов: при 87 патронах и магазине на 30 будет `/ 3`. Это задаёт атрибут `reserve="mags"` или команда `hud_wpn_ammo_reserve mags`.

#### Дополнительные атрибуты

Все атрибуты необязательны. Без них счётчик работает как раньше.

| Атрибут | Значение |
| --- | --- |
| `chamber` | Патрон в патроннике: `sum` (по умолчанию, `31`), `separate` (`30+1`), `dot` (`30` и точка `chamber_dot`) |
| `low` | Доля магазина, ниже которой патронов «мало», например `0.25` |
| `empty` | Сколько патронов считается «пусто», обычно `0` |
| `blink` | Частота мигания в герцах, когда патронов мало или нет |
| `empty_text` | Строка вместо цифры при пустом магазине, например `st_hud_reload` |
| `reserve` | `rounds` (по умолчанию) или `mags` |
| `mags_suffix` | Строка после запаса в магазинах, например `st_hud_mags` → `/ 3 маг.` |

#### Дочерние узлы

| Узел | Значение |
| --- | --- |
| `<anim on_shot="punch" on_reload="roll"/>` | `punch` — толчок цифры при выстреле, `roll` — плавный пересчёт при перезарядке и при переключении на подствольник |
| `<low_color>`, `<empty_color>` | Цвет цифры, когда патронов мало или нет |
| `<chamber_dot>` | Значок патрона в патроннике для `chamber="dot"` |
| `<ammo_pips>` | Ряд значков патронов вместо цифры для малых магазинов |

Атрибуты `anim`: `punch_time` (с), `punch_x`, `punch_y` (сдвиг в пикселях), `roll_time` (с). Дочерний `<punch_color>` задаёт цвет вспышки.

Атрибуты `ammo_pips`: `max` (самый большой магазин, для которого показывать значки, по умолчанию 10), `texture`, `pip_width`, `pip_height`, `spacing`, `vertical="1"`, `replace_text="0"` (не скрывать цифру). Цвета — дочерние `<active_color>` и `<spent_color>`.

```xml
<static_ammo_adaptive x="910" y="698" width="72" height="36" low="0.25" empty="0" blink="3" chamber="separate">
  <clip_text …/>
  <total_text …/>
  <anim on_shot="punch" on_reload="roll" punch_y="-2"/>
  <low_color color="hd_warning"/>
  <empty_color color="hd_negative"/>
  <ammo_pips x="0" y="30" width="72" height="6" max="8" pip_width="6" texture="ui_hud_pip">
    <spent_color r="255" g="255" b="255" a="60"/>
  </ammo_pips>
</static_ammo_adaptive>
```

### Запас по типам патронов

Узел `static_ammo_types` выводит все типы патронов оружия с количеством, например `ПС 120  БП 40`. Текущий тип подсвечен.

| Атрибут / дочерний узел | Значение |
| --- | --- |
| `separator` | Разделитель между типами, по умолчанию два пробела |
| `min_types` | Показывать, только если типов не меньше этого числа, по умолчанию 2 |
| `<active_color>`, `<inactive_color>` | Цвет текущего и остальных типов |

Подпись берётся из `hud_label` патрона, без него — из `inv_name_short`.

### Старый счётчик

Используется, если `static_ammo_adaptive` нет:

| Узел | Значение |
| --- | --- |
| `static_cur_ammo` | Патроны в магазине |
| `static_fmj_ammo`, `static_ap_ammo`, `static_third_ammo` | Запас по типам патронов |
| `static_ammo` | Строка `магазин/всего` внутри `static_weapon` |
| `static_grenade` | Гранаты подствольника |
| `active_ammo_color`, `inactive_ammo_color` | Цвет текущего и остальных типов патронов |

В режиме плашки `caliber` поля `static_fmj_ammo` и `static_ap_ammo` скрываются.

## Плашка (static_wpn_icon)

Режим задаётся атрибутом `mode`:

| `mode` | Что показывает |
| --- | --- |
| `icon` (по умолчанию) | Иконку текущего патрона из инвентарного атласа |
| `ammo_text` | Короткое название патрона (`inv_name_short`), с `show_weapon_name="1"` — название оружия |
| `caliber` | Подпись калибра в `caliber_text` и иконку класса в `caliber_icon` |

Дочерние узлы для `caliber`:

| Узел | Значение |
| --- | --- |
| `caliber_text` | Подпись (`hud_label` патрона). Если узла нет, подпись выводится на самой плашке |
| `caliber_icon` | Иконка класса патрона. Текстуру и SVG задаёт класс, указывать их в XML не нужно |

Для детектора и болта (с адаптивным счётчиком — ещё для ножа и бинокля) в режиме `caliber` выводится `hud_label` предмета, а без него — короткое имя предмета.

Если для режима `caliber` нет ни одного источника данных (ни LTX-классов, ни XML-каталога), плашка переключается в `ammo_text`, а в лог пишется `! Caliber HUD: cannot load`.

Размер иконки в режиме `icon` масштабируется параметром `WeaponIconScale` в `engine_external.ltx`.

### Дополнительные узлы плашки

| Узел | Что показывает |
| --- | --- |
| `next_ammo` | Следующий тип патронов, который есть в рюкзаке: `> БП`. Префикс — атрибут `prefix` |
| `no_ammo_color` | Цвет подписи, когда у игрока нет ни одного подходящего патрона |
| `no_ammo` | Отдельная надпись для того же случая |
| `condition_bar` | Полоска состояния оружия (прогресс-бар, `min="0" max="1"`) |
| `broken_icon` | Значок, когда у оружия появляется шанс осечки |

Координаты дочерних узлов считаются от плашки.

## Классы патронов

Класс задаёт, как выглядит группа патронов: обычные, бронебойные, экспансивные и так далее. Один класс используется и на HUD, и для метки в инвентаре.

### Реестр классов

```ini
[hud_ammo_classes]
regular   = hud_ammo_class_regular
ap        = hud_ammo_class_ap
```

Слева имя класса, справа секция с его описанием.

### Секция класса

| Ключ | Значение |
| --- | --- |
| `svg` | SVG-иконка на HUD. Если задана, используется вместо `icon` |
| `icon` | Растровая иконка на HUD (id из `textures_descr`) |
| `short` | Подпись по умолчанию, если у патрона нет `hud_label` |
| `mark_texture` | Метка в инвентаре: `.svg` или id текстуры. Без этого ключа класс метку не добавляет |
| `mark_size` | Размер метки, например `20,20` |
| `mark_anchor` | Угол: `top_left`, `top_right`, `bottom_left`, `bottom_right` |
| `mark_offset` | Смещение метки |
| `mark_clr` | Цвет метки |
| `tint` | Цвет иконки на HUD: `r,g,b` или `r,g,b,a` |

### Секция патрона

```ini
![ammo_5.45x39_ap]
hud_ammo_class = ap
hud_label      = ui_hud_caliber_545_ap
```

| Ключ | Значение |
| --- | --- |
| `hud_ammo_class` | Имя класса из `[hud_ammo_classes]` |
| `hud_label` | Строка из string table для подписи калибра |

`hud_label` можно задать любому предмету, например детектору: `hud_label = st_detector1`.

### Метки в инвентаре

Если у патрона есть `hud_ammo_class`, а у класса есть `mark_texture`, патрон получает метку автоматически. Ключи `item_custom_mark*` у самого предмета главнее значений класса. Чтобы убрать метку у одного патрона, достаточно написать `item_custom_mark = false`.

### Добавление патронов из аддона

Достаточно одной DLTX-правки на каждый патрон, копировать общий файл не нужно:

```ini
![ammo_9x21_sp10]
hud_ammo_class = ap
hud_label      = ui_hud_caliber_9x21
```

Секция патрона должна существовать в игре, иначе в логе появится `DLTX ERROR`. Поэтому правки для патронов конкретного мода держите в аддоне этого мода.

## Режим огня (static_fire_mode)

| `mode` | Что показывает |
| --- | --- |
| `raw` (по умолчанию) | Код режима как есть: `1`, `2`, `3`, `A` |
| `label` | Локализованную подпись |
| `icon` | Иконку. Если иконки нет, выводит код текстом |

Дочерний `<text>` задаёт стиль текста. Он нужен и в режиме `icon` — на случай, когда иконки нет.

### Таблица режимов

```ini
[hud_fire_modes]
single  = ui_inGame2_icon_fmode_single, ui_fire_mode_single
auto    = ui_inGame2_icon_fmode_auto, ui_fire_mode_auto
burst_2 = ui_inGame2_icon_fmode_2burst, ui_fire_mode_burst_2
burst_3 = ui_inGame2_icon_fmode_3burst, ui_fire_mode_burst_3
burst_n = ui_inGame2_icon_fmode_3burst, ui_fire_mode_burst_3
```

Значение — `иконка, строка подписи`, любое из двух можно оставить пустым. `burst_N` — очередь из N выстрелов, `burst_n` — запасной вариант для любой очереди без своего ключа.

Порядок поиска:

1. `<mode_mapping text="…" icon="…"/>` или `<mode_label text="…" st="…"/>` внутри `static_fire_mode` — точное совпадение кода.
2. `[hud_fire_modes]`.
3. Код текстом.

Если в XML нет алиасов и в игре нет секции `[hud_fire_modes]`, используются встроенные значения: иконки `icon_fmode_*` и подписи `ui_fire_mode_*`.

### Подствольник

Ключ `grenade_launcher` в `[hud_fire_modes]` включает отдельный режим для подствольника: в режиме ГП индикатор показывает его иконку или подпись. Без ключа поведение прежнее.

```ini
grenade_launcher = , ui_fire_mode_gl
```

### Подсказка при переключении

Дочерний узел `<hint>` внутри `static_fire_mode` на короткое время показывает название нового режима. Координаты считаются от `hud_states`.

| Атрибут | Значение |
| --- | --- |
| `duration` | Время показа в секундах, по умолчанию `0.6` |
| `view` | `label` (по умолчанию) или `raw` |

### Полоса режимов

Узел `fire_mode_strip` показывает все режимы оружия в ряд, текущий подсвечен.

| Атрибут / дочерний узел | Значение |
| --- | --- |
| `view` | `icon` (по умолчанию), `label`, `raw` |
| `item_width`, `item_height`, `spacing` | Размер ячейки и отступ |
| `vertical` | `1` — столбиком |
| `hide_single` | `1` (по умолчанию) — скрывать, если режим один |
| `<text>` | Шрифт подписей |
| `<active_color>`, `<inactive_color>` | Цвет текущего и остальных режимов |

## События

| Узел | Когда показывается |
| --- | --- |
| `static_misfire` | Осечка. Атрибут `blink` — частота мигания. В строке можно указать клавишу: `$$ACTION_WPN_RELOAD$$` |
| `reload_progress` | Перезарядка. Узел как у `progress` (`CUIProgressShape`) |
| `static_ammo_pickup` | Игрок смотрит на подходящие патроны. Атрибуты `format` (`+%d`) и `show_name="1"` |

```xml
<static_misfire x="890" y="682" width="125" height="16" blink="2">
  <text font="hd_text_16" align="c" color="hd_negative">st_hud_misfire</text>
</static_misfire>
```

## Контекстный показ

Когда включён контекстный показ (`hud_contextual_status 1`), блок оружия появляется только при действии. Атрибут `contextual="always"` у отдельного узла оставляет его видимым всегда. Работает для `static_ammo_adaptive`, `static_wpn_icon`, `static_fire_mode`, `static_ammo_types`, `fire_mode_strip` и других узлов блока.

Узлы событий (`static_misfire`, `reload_progress`, `static_ammo_pickup`, `hint`) по умолчанию видны всегда. `contextual="auto"` подчиняет их общему правилу.

## Lua API

Модуль `hud_weapon`:

| Функция | Действие |
| --- | --- |
| `hud_weapon.set_visible(bool)` | Скрыть или показать весь блок оружия |
| `hud_weapon.is_visible()` | Текущее состояние |
| `hud_weapon.flash()` | Показать блок при контекстном показе и толкнуть счётчик |
| `hud_weapon.set_badge_override(string)` | Заменить подпись плашки (id строки или текст) |
| `hud_weapon.clear_badge_override()` | Вернуть обычную подпись |
| `hud_weapon.set_callback(event, "script.func")` | Подписаться на событие |
| `hud_weapon.clear_callback(event)` | Отписаться |

События:

| Событие | Аргументы |
| --- | --- |
| `ammo_low` (`on_hud_ammo_low`) | `(id оружия, патронов в магазине)`, когда патронов стало мало или нет. Нужен атрибут `low` или `empty` |
| `fire_mode_changed` (`on_hud_fire_mode_changed`) | `(id оружия, код режима)`: `1`, `2`, `3`, `A`, `GL` |

```lua
function on_game_start()
	hud_weapon.set_callback("ammo_low", "my_script.on_ammo_low")
end

function on_ammo_low(id, clip)
	printf("hud: мало патронов у [%d]: %d", id, clip)
end
```

## Консольные команды

| Команда | Значения | Описание |
| --- | --- | --- |
| `hud_wpn_badge` | `auto`, `icon`, `ammo_text`, `caliber` | Режим плашки. `auto` — как в XML |
| `hud_wpn_firemode` | `auto`, `raw`, `label`, `icon` | Режим индикатора огня. `auto` — как в XML |
| `hud_wpn_ammo_reserve` | `auto`, `rounds`, `mags` | Запас в патронах или в магазинах. `auto` — как в XML |
| `hud_wpn_preset` | имя пресета | Выполняет команды из секции `[hud_wpn_preset_<имя>]` |
| `hud_reload_layout` | — | Перечитывает `system.ltx` и раскладку HUD без перезапуска уровня |

Команды `hud_wpn_*` сохраняются в `user.ltx` и применяются сразу, без перезагрузки уровня.

### Пресеты

Пресет — секция LTX со списком консольных команд. Разрешены только команды `hud_*`.

```ini
[hud_wpn_preset_minimal]
hud_wpn_badge        = icon
hud_wpn_firemode     = raw
hud_wpn_ammo_reserve = mags
```

`hud_wpn_preset minimal` применяет её. HD HUD добавляет пресеты `minimal`, `classic`, `detailed` и пункт в меню настроек аддона.

## Совместимость

Старые раскладки работают без изменений. Атрибут `mode` главнее старых атрибутов, если указаны оба.

| Старый атрибут | Новый |
| --- | --- |
| `static_wpn_icon caliber="1"` | `mode="caliber"` |
| `static_wpn_icon display_mode="text"` | `mode="ammo_text"` |
| `static_fire_mode use_icon="1"` | `mode="icon"` |
| `static_fire_mode use_text_labels="1"` | `mode="label"` |

Старый XML-каталог калибров тоже поддерживается:

```xml
<hud_group_catalog>
  <group icon="ui_ammo_caliber_icon_ap" svg="ui_ammo_caliber_icon_ap_hud.svg">
    <section name="ammo_5.45x39_ap">ui_hud_caliber_545_ap</section>
  </group>
</hud_group_catalog>
```

Файл берётся из `configs/ui/`, имя указывается атрибутом `hud_group_catalog` (или `caliber_config`). Без атрибута движок ищет `hud_group_catalog.xml`, но только если в игре нет секции `[hud_ammo_classes]`. Если есть оба источника, данные патрона из LTX главнее XML.

## Частые проблемы

| Симптом | Причина |
| --- | --- |
| Вместо иконки режима огня цифра | Нет ключа в `[hud_fire_modes]` или текстуры в `textures_descr` |
| Плашка калибра пустая | У патрона нет `hud_ammo_class` / `hud_label` |
| `! HudAmmoClass: unknown class [x]` | Класса `x` нет в `[hud_ammo_classes]` |
| `!!!DLTX ERROR Attemped to override section` | Правка для патрона, которого нет в текущей игре |
| Цифра счётчика не мигает и не меняет цвет | Нет атрибута `low` / `empty` или узлов `low_color` / `empty_color` |
| Не видно `ammo_pips` | Магазин больше `max`, или включён подствольник |
| `! hud_wpn_preset: section [...] not found` | Нет секции `[hud_wpn_preset_<имя>]` |

Смежный материал: [общая информация](general-information.md), [обзор UI](ui-advanced-features.md), [SVG-иконки](svg-icons.md), [параметры предметов](item-parameters.md).
