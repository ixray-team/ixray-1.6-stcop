# Контекстное меню предмета
> [!IMPORTANT]
> **Статус**: Поддерживается <br>
> **Минимальная версия**: 1.5

Меню актёра (`CUIActorMenu`) строит контекстное меню предмета по правой кнопке мыши в `CUIPropertiesBox`.
Скрипты могут добавлять свои пункты, убирать движковые, ставить пункт в выбранное место и обрабатывать
клик по нему. Одно и то же меню используется в инвентаре, при торговле, при обыске трупа или ящика и в окне
апгрейда у механика, поэтому в каждый колбэк передаётся текущий режим.

## Движковые колбэки

Два колбэка читаются из секции `[callbacks]` файла `game_global.ltx`:

```ini
OnActorMenuPropBoxAddItems = actor_menu.prop_box_add_items
OnActorMenuPropBoxClicked = actor_menu.prop_box_clicked
```

Оба вызываются как `(prop_box, item, menu_mode)`:

* `prop_box` — заполняемый `CUIPropertiesBox`;
* `item` — предмет под курсором, `game_object`;
* `menu_mode` — число из `EMenuMode`.

`OnActorMenuPropBoxAddItems` вызывается после того, как движок добавил свои пункты, и до показа меню.
Здесь скрипт может добавить, удалить и переставить пункты. Меню показывается только если в нём остался
хотя бы один пункт: удалили все — меню не появится; добавили свои к предмету без движковых пунктов —
появится.

`OnActorMenuPropBoxClicked` вызывается для пунктов с тегом `10000` и выше (`PropertiesBoxScriptTagBegin`),
которые движок сам не обрабатывает. Движковые пункты работают как раньше и в скрипт не попадают.

## События

`actor_menu.script` рассылает оба момента как сигналы, так что аддону не нужно править `game_global.ltx`:

```lua
on_actor_menu_prop_box_fill(prop_box, item, menu_mode)
on_actor_menu_prop_box_click(prop_box, item, menu_mode, tag)
```

```lua
RegisterScriptCallback("on_actor_menu_prop_box_fill", function(prop_box, item, menu_mode)
	printf("menu filled in mode %s, %s entries", menu_mode, prop_box:GetItemsCount())
end)

RegisterScriptCallback("on_actor_menu_prop_box_click", function(prop_box, item, menu_mode, tag)
	printf("entry with tag %s clicked on %s", tag, item:section())
end)
```

Оба имени должны быть в списке интерцептов — `ixr_framework/modules/ixr_module_signals.script`, а если
файл `__ixr_override_signals_intercepts.script` существует, то в нём, потому что он заменяет список
модуля. События, которых нет в этом списке, `RegisterScriptCallback` и `SendScriptCallback` молча
игнорируют.

## Добавление пункта

Способ добавления ровно один:

```lua
local tag = prop_box:AddItem("st_my_action", PropBoxPos.ending)
```

Тег выдаёт движок и возвращает его же, поэтому два мода не могут получить один и тот же тег: каждый пункт
получает следующий свободный номер начиная с `10000` (`PropertiesBoxScriptTagBegin`). Возвращённое
значение надо запомнить, чтобы узнать свой пункт в обработчике клика в этом же открытии меню.

`position` — это либо точный индекс, либо одна из именованных позиций:

| Позиция | Куда встанет пункт |
| --- | --- |
| не указана или `PropBoxPos.ending` (`-1`) | в конец списка |
| `PropBoxPos.starting` (`-2`) | в начало списка |
| `PropBoxPos.center` (`-3`) | перед средним пунктом |
| `0`, `1`, `2`, … | ровно этот индекс; слишком большой означает конец |

`PropBoxPos` публикуется глобальной таблицей из `actor_menu.script`; её значения — `-2` (начало), `-3`
(центр) и `-1` (конец), поэтому можно писать и обычные числа.

```lua
prop_box:AddItem("st_my_action")                     -- в конец
prop_box:AddItem("st_my_action", PropBoxPos.starting)   -- в начало
prop_box:AddItem("st_my_action", PropBoxPos.center)  -- в середину
prop_box:AddItem("st_my_action", 3)                  -- на индекс 3
```

## Положение относительно движковых пунктов

Чтобы поставить пункт над группой выброса движка («выбросить», «выбросить все», «выбросить количество»),
найдите индекс первого пункта с тегом `INVENTORY_DROP_ACTION` — он общий у всех трёх:

```lua
local function find_tag_index(prop_box, tag)
	for i = 0, prop_box:GetItemsCount() - 1 do
		if prop_box:GetItemTagByIdx(i) == tag then
			return i
		end
	end

	return -1
end

local drop = find_tag_index(prop_box, ui_events.INVENTORY_DROP_ACTION)
prop_box:AddItem("st_my_action", drop) -- -1 добавляет в конец
```

## API контейнера

| Вызов | Описание |
| --- | --- |
| `prop_box:AddItem(text)` | Добавляет пункт в конец и возвращает его тег. |
| `prop_box:AddItem(text, position)` | Добавляет пункт в позицию `position` и возвращает его тег. |
| `prop_box:RemoveItem(tag)` | Удаляет первый пункт с тегом; если тега нет, ничего не делает. |
| `prop_box:RemoveAll()` | Удаляет все пункты. |
| `prop_box:GetItemsCount()` | Количество пунктов в меню. |
| `prop_box:GetItemTagByIdx(index)` | Тег пункта по индексу или `4294967295`, если индекс вне диапазона. |
| `prop_box:GetSelectedItem()` | `CUIListBoxItem`, по которому кликнули или который подсвечен. |

`CUIListBoxItem`:

| Вызов | Описание |
| --- | --- |
| `item:GetTAG()` | Тег пункта; в событии клика он уже приходит четвёртым аргументом. |
| `item:GetData()` | Движковая нагрузка числом (номер слота, `INVENTORY_ALL_CODE` и т.п.); у скриптовых пунктов `0`, потому что Lua не может хранить `void*`. |
| `item:GetTextItem()` | `CUIStatic` с текстом пункта. |

## Теги

Скриптовые пункты тегирует движок, начиная с `10000` (`PropertiesBoxScriptTagBegin`). Движковые пункты
остаются ниже этого значения и сохраняют свои теги; они экспортированы константами `ui_events` и годятся
для `RemoveItem` и для поиска индекса выше:

```lua
ui_events.INVENTORY_DROP_ACTION
ui_events.INVENTORY_EAT_ACTION
ui_events.INVENTORY_EAT2_ACTION
ui_events.INVENTORY_EAT3_ACTION
ui_events.INVENTORY_EAT4_ACTION
ui_events.INVENTORY_EAT5_ACTION
ui_events.INVENTORY_DONATE_ACTION
ui_events.INVENTORY_PLAY_ACTION
ui_events.INVENTORY_TO_BELT_ACTION
ui_events.INVENTORY_TO_SLOT_ACTION
ui_events.INVENTORY_TO_BAG_ACTION
ui_events.INVENTORY_SHOP_OFFER_ITEM_ACTION
ui_events.INVENTORY_SHOP_UNOFFER_ITEM_ACTION
ui_events.INVENTORY_SHOP_CHOOSE_ITEM_ACTION
ui_events.INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION
ui_events.INVENTORY_ATTACH_ADDON
ui_events.INVENTORY_REPAIR
ui_events.INVENTORY_UPGRADE
ui_events.INVENTORY_ATTACH_SCOPE_ADDON
ui_events.INVENTORY_DETACH_SCOPE_ADDON
ui_events.INVENTORY_ATTACH_SILENCER_ADDON
ui_events.INVENTORY_DETACH_SILENCER_ADDON
ui_events.INVENTORY_ATTACH_GRENADE_LAUNCHER_ADDON
ui_events.INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON
ui_events.INVENTORY_RELOAD_MAGAZINE
ui_events.INVENTORY_UNLOAD_MAGAZINE
ui_events.INVENTORY_SELL_ITEM
ui_events.INVENTORY_PARSE_ITEM
ui_events.INVENTORY_TO_QUICK_SLOT_1
ui_events.INVENTORY_TO_QUICK_SLOT_2
ui_events.INVENTORY_TO_QUICK_SLOT_3
ui_events.INVENTORY_TO_QUICK_SLOT_4
```

## Пример

Пункт над группой выброса, который узнаёт себя по тегу, выданному движком:

```lua
local TAG_DISMANTLE

RegisterScriptCallback("on_actor_menu_prop_box_fill", function(prop_box, item, menu_mode)
	if menu_mode ~= EMenuMode.mmInventory then
		return
	end

	local drop = -1
	for i = 0, prop_box:GetItemsCount() - 1 do
		if prop_box:GetItemTagByIdx(i) == ui_events.INVENTORY_DROP_ACTION then
			drop = i
			break
		end
	end

	TAG_DISMANTLE = prop_box:AddItem("st_dismantle", drop)
end)

RegisterScriptCallback("on_actor_menu_prop_box_click", function(prop_box, item, menu_mode, tag)
	if tag == TAG_DISMANTLE then
		printf("dismantle %s", item:section())
	end
end)
```

## Режим меню

`EMenuMode` экспортирован как таблица чисел, и `menu:GetMenuMode()`, и аргумент `menu_mode` колбэков
возвращают одно и то же значение:

```lua
local menu = ActorMenu.get_actor_menu()

if menu:GetMenuMode() == EMenuMode.mmTrade then
	-- trading
end
```
