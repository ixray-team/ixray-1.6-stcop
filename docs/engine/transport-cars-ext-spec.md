# Техническая спецификация: перенос транспорта X-Ray-Cars-Ext в IXRAY 1.6 STCOP

Статус: утверждена  
Дата: 2026-11-01  
Источник функциональности: `H:\S.T.A.L.K.E.R. - Lost Alpha DC\X-Ray-Cars-Ext`  
Текущий проект: `H:\IXRAY\ixray-1.6-stcop`  
Ресурсы текущего аддона: `H:\IXRAY\ixr_addons\carpack`  
Ресурсы источника: `H:\S.T.A.L.K.E.R. - Lost Alpha DC\pack\gamedata_mod`

## 1. Обзор

Текущий `CCar` в IXRAY умеет базовый транспорт: физический shell, колёса, двери, одну турель, фары, выхлоп, повреждения, взрыв, топливо и простой HUD. X-Ray-Cars-Ext содержит существенно более полную реализацию: модель ДВС с кривой мощности, КПП/CVT, ABS, дифференциал, подвеску, дрифт/nitro, рекурсивные двери, несколько турелей, пять групп света, расширенную звуковую state-machine, пять камер, 3D-приборы на костях и детальную конфигурацию через OGF user data.

Задача — заменить ядро транспорта реализацией Cars-Ext, сохранив архитектурные контракты IXRAY: `xrGame`-only, текущий Lua API, нативный UI, `bind_physic_object`, текущий MP-слой и кросс-платформенную сборку. Первая итерация — одиночная игра на трёх текущих машинах `carpack`; полноценная клиент-серверная синхронизация выделена в отдельную фазу.

## 2. Архитектурное решение

### 2.1. Принципы

1. **Cars-Ext — эталон поведения.** Формулы, порядок обновления, параметры и структура классов берутся из Cars-Ext. Отклонения допускаются только там, где API IXRAY отсутствует или несовместим, и фиксируются в реестре отклонений.
2. **`CCar` остаётся единым data-driven классом.** Декомпозиция на ECS/компоненты не выполняется: это уменьшает риск расхождения с источником и сохраняет все текущие `cast_car()`-контракты.
3. **Ядро не меняет движковые модули.** `xrEngine`, `xrPhysics`, `xrRender`, `xrSound` не изменяются. Если фича требует правки движка, она упрощается, опускается или уходит в extras.
4. **Сначала SP, затем MP.** Ядро проектируется с точками расширения для сети, но не расширяет текущий `SyncRead/SyncWrite`. Текущий MP-слой должен продолжать компилироваться и работать в прежнем объёме.
5. **Новые сейвы.** Формат сохранения меняется; миграция старых сохранений не выполняется.
6. **Контент — только `carpack`.** Три текущие машины; меши/конфиги LA не копируются. Иконки и локализация LA не переносятся.

### 2.2. Модули и файлы

| Файл/группа | Действие | Примечание |
| --- | --- | --- |
| `src/xrGame/Car.h`, `Car.cpp` | Заменить ядром Cars-Ext, вернуть IXRAY-специфику | 13 базовых классов, `XREFLECT`, MP-методы, `cast_car()` |
| `src/xrGame/CarWheels.cpp` | Заменить | Hinge2, подвеска, ABS, дифференциал, slip |
| `src/xrGame/CarDoors.cpp` | Заменить | `SDoor` вместо `CCarDoor`; рекурсивные двери, багажник |
| `src/xrGame/CarDoors.h` | Удалить или оставить пустой shim | Внешних пользователей `CCarDoor` нет; проверить CMake |
| `src/xrGame/CarLights.h`, `CarLights.cpp` | Заменить | Пять групп света; flare-эффекты упрощаются |
| `src/xrGame/CarWeapon.h`, `CarWeapon.cpp` | Заменить | `CCarTurret` + `CCarWeapon`, ракеты, слоты |
| `src/xrGame/CarSound.cpp` | Заменить | `SCarSound` state-machine; OpenAL/`ref_sound` |
| `src/xrGame/CarInput.cpp` | Заменить, сохранить MP-отправку | `GAME_EVENT_MP_CAR_INPUT`, текущие биндинги |
| `src/xrGame/CarExhaust.cpp` | Заменить | Частицы выхлопа, nitro/pop |
| `src/xrGame/CarDamageParticles.h`, `.cpp` | Заменить | Партиклы повреждений |
| `src/xrGame/CarCameras.cpp` | Заменить | Пять камер, FOV-эффекты, инерция |
| `src/xrGame/car_memory.h`, `.cpp` | Добавить | AI-видимость для турелей и `isObjectVisible` |
| `src/xrGame/CarScript.cpp` | Не переносить | Lua-контракт реализуется через `XREFLECT` в `Car.h` |
| `src/xrGame/DBG_Car.cpp` | Опционально | Только DEBUG; не влияет на приёмку |
| `src/xrGame/ActorVehicle.cpp`, `ActorInput.cpp`, `ActorAnimation.*` | Адаптировать | Вход/выход, анимации, ввод, `use_Holder` |
| `src/xrGame/Actor.*` | Минимально адаптировать | `m_holder`, `m_holderID`, HUD, тени |
| `src/xrGame/Level.cpp` | Добавить проход 3D-приборов | `CCar::Draw_3D_UI` из `CLevel::Render` |
| `src/xrGame/ui/UICarPanel.*` | Расширить | Скорость, RPM, передача, топливо, здоровье |
| `src/xrGame/ui/UICarBodyWnd.*` | Сохранить/адаптировать | Нативный багажник |
| `src/xrGame/UIMainIngameWnd.*`, `UIGameCustom.cpp`, `UIActorMenu.cpp` | Адаптировать | HUD, окно багажника, иконка/имя машины |
| `src/xrGame/HUDManager.*` | Адаптировать при необходимости | Скрытие HUD, звуковые/light-эффекты в xrGame |
| `src/xrGame/Inventory.cpp` | Проверить/адаптировать | Инвентарь машины, `trunk_capacity` |
| `src/xrGame/console_commands.cpp` | Опционально | Отладочные `rs_car_*`, включая пересоздание машины `rs_car_reload` |
| `src/xrGame/CMakeLists.txt` | Проверить | Новые `car_memory.*`, удалённый `CarDoors.h` |
| `src/xrServerEntities/...` | Расширить MP-состояние | `CSE_ALifeCar`: `Seat`, `Owner`, `health`, `fuel`, `door_states`, `wheel_states` в формате B |
| `gamedata/configs/misc/vehicles.ltx` | Оставить/минимально править | Три item-секции |
| `gamedata/configs/models/vehicles/*.ltx` | Оставить | Три модели, подключаются через OGF `#include` |

### 2.3. Иерархия и контракты классов

`CCar` сохраняет роль «god object» и наследует:

- `CEntity`
- `CScriptEntity`
- `CPHUpdateObject`
- `CHolderCustom`
- `CPHSkeleton`
- `CDamagableItem`
- `CPHDestroyable`
- `CPHCollisionDamageReceiver`
- `CHitImmunity`
- `CExplosive`
- `CRocketLauncher`
- `CDelayedActionFuse`
- `CInventoryOwner`

Ключевые контракты:

- `cast_car()` возвращает `CCar*`; все текущие вызовы в `Actor`, `HUDManager`, `PDA`, `burer`, `CHolderCustom` сохраняются.
- `CHolderCustom` по-прежнему поддерживает **одного владельца**; пассажирские места (`passenger_place_*`) — это места в той же машине, а не отдельные владельцы.
- `CCar` остаётся `final`; отдельный MP-класс в ядре не создаётся.
- `CCar::allowWeapon()` и `CCar::HUDView()` сохраняют текущую семантику; `HUDView()` — только первая камера.
- `CCar::GetInventory()` и инвентарь машины сохраняются; `CUICarBodyWnd` продолжает работать.
- `CCar::Use()` приоритизирует ближайший интерактивный элемент: `usable_bones`, багажник, дверь; вход выполняется только если интерактивных элементов нет. Из первого лица на сиденье сначала проверяется пересадка на другое место в конусе взгляда.
- `CCar::DoExit()` выбирает ближайшую/открытую дверь, затем `ExitPosition()`.
- `CCar::attach_Actor()` ставит актёра на место из `m_pending_seat` (вход или сейв) и откатывается на водительское, если место невалидно; `detach_Actor()` очищает владельца, текущее и отложенное места, камеру, HUD, видимость актёра и звуковой фактор.
- `m_sits_transforms` — фиксированная трансформация водительского места. Текущая поза актёра берётся через `CurrentSeatTransform()`: водительское место или выбранное пассажирское; список мест очищается в `detach_Actor()`/`net_Destroy()`.

Новые/заменяемые вспомогательные типы:

- `SWheel`, `SWheelDrive`, `SWheelSteer`, `SWheelBreak`
- `SDoor` (заменяет `CCarDoor`), состояния `opening/closing/opened/closed/broken`
- `SCarSound`
- `SExhaust`
- `CCarLights`, `SCarLight`
- `CCarTurret`, `CCarWeapon`
- `CCarDamageParticles`
- `car_memory`
- массив из пяти камер (`EctFirstCam`, `EctSecondCam`, `EctThridCam`, `EctFourthCam`, `EctFiveCam`); пятая — отладочная и отсутствует в Release/Shipping

### 2.4. Конфигурация и поток данных

Источник истины — OGF user data, но фактически это цепочка:

```
spawn-секция (class=SCRPTCAR, visual=...ogf)
  -> OGF chunk 0x11 (USERDATA)
     -> #include "models\vehicles\<model>.ltx"
        -> CInifile
           -> CCar::ParseDefinitions()
           -> CCar::Init()
```

Проверено: OGF-меши `carpack` идентичны LA, user data содержит `#include` на `configs/models/vehicles/*.ltx`. Переэкспорт OGF не требуется.

Два независимых источника параметров:

1. **`pSettings` (item-секция `vehicles.ltx`)** — параметры экземпляра:
   `fuel_tank`, `fuel_consumption`, `fuel_speed_factor`, `fuel_speed_optimal`, `fuel_rpm_factor`, `fuel_gas_factor`, `trunk_capacity`, `trunk_distance`, `hit_stall_threshold`, `handbrake_rpm_threshold`, `slip_sliding_threshold`, `vel_sliding_threshold`, `friction_*`, `rain_friction_loss_scale`, `steer_*`, `drift_*`, `brake_boost`, `switch_shake_boost`, `engine_shake_boost`, `wheels_spin_factor_*`, `wheels_sound_delay`, `tire_*`, `poltergeist_can_lift`, `icon`, `damage`, `immunities`, `collide`, `physics_common`.
2. **`LL_UserData` (модельный ltx)** — параметры машины:
   `[car_definition]`, `[transmission_gear_ratio]`, `[lights]` + секции ламп, `[car_sound]`, `[doors]` + секции дверей, `[wheels_params]` + секции колёс, `[damage_particles]`, `[damage_items]`, `[air_resistance]`, `[explosion]`, `[destroyed]`, `[mounted_weapon_definition]`, `[animations]`, секции приборов (`[speedometer]`, `[tachometer]`, `[fuel]`, `[temp]`, `[gear]`, `[fan]`, `[clock_*]`), `[car_firsteye_cam]`, `[car_look_cam]`, `[car_free_cam]`, `[disable]`.

`poltergeist_can_lift` (bool, default `false`) разрешает полтергейсту поднимать и бросать эту машину. Для разрешённой машины обходится ограничение `Tele_Object_Max_Mass`.

`driver_hands_stretch` в секции машины `vehicles.ltx` задаёт, какую долю недостающего до руля или рычага расстояния добирает растяжение руки водителя. Диапазон `0..1`: `0` (по умолчанию) — сдвигается плечо, `0.5` — сдвиг и растяжение поровну, `1` — плечевой сустав остаётся на месте. Если кисть и так достаёт до цели, параметр на позу не влияет.

Правила:

- Отсутствующий необязательный ключ → дефолт Cars-Ext + предупреждение в лог.
- Отсутствующая кость/колесо/дверь → подсистема отключается, машина спавнится.
- Отсутствующий `visual` → фатальная ошибка спавна.
- `[grass_coll_spheres]` читается, но игнорируется (grass collision — out of scope).
- Гироскопический режим и множитель инерции колёс удалены после тестов: на руление они не влияют. Параметр `gyroscopic_mode` из конфигов машин больше не читается.
- `flare*` принимается, но lens flare не создаётся; остаётся light/glow.
- `[car_definition]`: необязательный `camera_pos_firsteye_seat_offset = x, y, z` задаёт единую точку камеры первого лица для водителя и всех пассажиров. Смещение в метрах (вправо, вверх, вперёд) отсчитывается от начала модели игрока в осях кости места **после** применения `driver_position`/`driver_direction` или `passenger_position_N`/`passenger_direction_N`. Оно меняет положение камеры в салоне; направление взгляда, камеры турели и внешние виды сохраняют свои настройки.
- Ключ имеет приоритет и над `camera_pos_firsteye`, и над явно заданными `camera_pos_firsteye_passenger_N`; `0, 0, 0` ставит камеру в начало модели. Без ключа пассажир использует `camera_pos_firsteye_passenger_N`, а если его нет — водительский `camera_pos_firsteye` с запасным `camera_pos`. В карпаке общий параметр можно выставить один раз в `[veh_base_car_definition]` файла `configs/models/vehicles/veh_base.ltx`.
- `[mounted_weapon_definition]` дополнительно принимает `gunner_place_bone`, `gunner_position`, `gunner_direction`, `gunner_anim`: модель стрелка переезжает на кость турели и вращается вместе с ней. Без `gunner_place_bone` привязка выключена. Само перемещение включает только кость: при отсутствии `gunner_position`/`gunner_direction` стрелок ставится в начало кости без смещения и дополнительного поворота. Эти ключи читаются только из `[mounted_weapon_definition]`; водительское место описывают отдельные `driver_position`/`driver_direction` из `[car_definition]`. Поза всегда строится от стоячих idle, а `gunner_anim` — список циклов через запятую, играющих поверх базы по своим партициям скелета (только торс, только ноги, несколько сразу). Пустое значение оставляет чистую стоячую стойку. Неизвестный цикл не подменяет позу, а пишется в лог с именем цикла и секцией машины. `cam_pos_rel_look` — необязательное смещение точки вращения камер третьего лица от кости стрелка, а если `gunner_place_bone` не задан — от кости поворота турели (`rotate_y_bone`, затем `cam_bone`/`rotate_x_bone`; тот же формат, что у `cam_pos_rel`); если ключ задан, при активной турели любая камера третьего лица облетает её, а не центр машины, без ключа поведение прежнее. Подробности — в `docs/engine/transport-cars-ext-progress.md`, этапы 163, 167 и 175.
- Отдача турели — только камерная: ствол, прицеливание и суставы не смещаются, камера коротко «клюёт» вверх при выстреле. По умолчанию отдача выключена; включает её `cam_recoil = true` в `[mounted_weapon_definition]` (для турели со вторым орудием — `cam_recoil_1`). Значения берутся из секции `wpn_section` (например, `[stationary_mgun]`) по стандартным ключам `cam_dispersion`, `cam_dispersion_frac`, `cam_dispersion_inc`, `cam_max_angle`, `cam_max_angle_horz`, `cam_step_angle_horz`, `cam_relax_speed`; все ключи необязательны. Без `cam_dispersion` толчок за выстрел равен `fire_dispersion_base`, без `cam_max_angle_horz` горизонтальный предел равен `cam_max_angle`, а без `cam_max_angle` отдача практически не видна. Каждый выстрел начинается с нейтрального положения камеры и возвращается со скоростью `cam_relax_speed`, поэтому длинная очередь не уводит прицел вверх; ключ `cam_recoil_accumulate = true` в `wpn_section` возвращает накопление отдачи до `cam_max_angle` (по умолчанию выключено), и только в этом режиме учитывается `cam_dispersion_inc` — без накопления толчок за выстрел всегда равен `cam_dispersion`, иначе ствол с другим `wpn_section` (например, спаренный автомат) уводил бы камеру всё выше. Эффектор снимается при деактивации турели, выходе из машины и уничтожении машины, поэтому на оружие в руках актёра он не влияет.
- `wpn_section` / `wpn_section_N` принимают одну секцию или список через запятую (`wpn_section = stationary_mgun, wpn_pkm`). Используется первая секция, которая существует в текущем наборе конфигов, а остальные служат запасными вариантами: это позволяет одной модели машины работать в играх с разным набором оружия. Если не найдена ни одна секция, слот оружия пропускается, как и раньше.
- `[animations]`: `driver_animation_set` (`new`/`old`), `driver_animation_type` (`0..3`) и `passenger_animation_type`. Для пассажира значение `N` выбирает торс `norm_torso_<N>_idle_0`, а `N, V` — `norm_torso_<N>_idle_<V>`: тип `0..13`, вариант `0..1`, старый одиночный `N` равнозначен `N, 0`. Ноги `steering_legs_idle` и голова `head_idle_0` не меняются. Если запрошенного варианта нет, берётся вариант `0` того же типа, а если нет и его — `norm_torso_0_aim_0` с предупреждением в лог; старый набор или отсутствие `steering_legs_idle` — полнотельный seat idle водителя. `N` — число из имени клипа, а не индекс массива `m_torso`.

### 2.5. Lua-контракт

Сохраняется текущий `XREFLECT`-API:

- свойства: `fuel`, `fuel_tank`
- методы: `add_fuel`, `Action`, `SetParam`, `HasWeapon`, `CanHit`, `FireDirDiff`, `IsObjectVisible`, `CurrentVel`, `GetfHealth`, `SetfHealth`, `SetExplodeTime`, `ExplodeTime`, `CarExplode`
- константы: `CCar.eWpnDesiredDir`, `eWpnDesiredPos`, `eWpnActivate`, `eWpnFire`, `eWpnAutoFire`, `eWpnToDefaultDir`
- конструктор `CCar()`

Добавляются совместимые алиасы Cars-Ext:

- `GetFuel()`
- `Refuel()`
- `ShowTrunk()`
- `OpenTrunkBone()`
- `CloseTrunkBone()`
- `TrunkBoneWorldPos()`
- `engaged()` (через `CHolderCustom`/`holder`)

`CarScript.cpp` из Cars-Ext не переносится; то же поведение реализуется через `XPROPERTY(LuaCallable)`.

Сохраняются:

- `usable_bones` / `usable_bones_callback`;
- `on_use_trunk` как опциональный алиас, если секция присутствует;
- `holder`-методы `engaged`, `Action`, `SetParam`, `SetEnterLocked`, `SetExitLocked`;
- `get_car`, `get_current_holder`, `attach_vehicle`, `detach_vehicle` — аудит и сохранение текущих реализаций.

### 2.6. Сеть и MP-слой

Ядро сохраняет текущий контракт; MP-этапы 192–193 добавляют синхронизацию места и состояния машины:

- `CCar::SyncRead` / `CCar::SyncWrite` — формат A: прежние поля (флаги, `Owner`, `Transmission`, `Seat`, позиции физики); новые поля состояния сюда не добавлялись.
- `CSE_ALifeCar::SyncRead` / `SyncWrite` — формат B: флаги, `Owner`, `Transmission`, `Seat`, `float health`, `float fuel`, двери (`u16` числа + `u8 state` + `float health`), колёса (`u16` числа + `float health`), `StateVec`.
- `CCar::net_Relevant()` = `IsMyCar() || OnServer()`.
- `CCar::net_Export` / `net_Import` — без изменений: канал `M_CL_UPDATE` не расширялся, потому что он читается с контролем размера чанка (`BEER`), а состояние передаётся игровыми событиями и форматом B.
- `GAME_EVENT_MP_CAR_INPUT` — сохраняется во всех обработчиках ввода при `OnClient()`; формат `ID машины + dik/id + pressed` не меняется. Сервер применяет ввод только если `CSE_ALifeCar::Owner` совпадает с актёром клиента-отправителя.
- `GAME_EVENT_MP_CAR_SEAT` — канал «владелец → сервер»: `ID машины + u8 места` (`0xFF` — выход). Отправляется `CCar::NotifyServerSeat()`/`NotifyServerExit()` на локальном входе/выходе и в `SwitchSeat()`, обрабатывается в `FreeMP/game_sv_freemp.cpp` через `CCar::ApplyReportedSeat()`.
- `GAME_EVENT_MP_CAR_STATE` — периодический отчёт владельца: `ID машины + место + двигатель + свет + передача + health + fuel + двери + колёса`, не чаще раза в 200 мс из `CCar::ReportServerState()`. Обработчик проверяет владельца и пишет значения в `CSE_ALifeCar` и runtime `CCar` (`ApplyReportedState()`).
- `CSE_ALifeCar` — добавлены `Seat`, `Owner`, `health`, `fuel`, `door_states`, `wheel_states`. Сервер публикует их в `CCar::shedule_Update()` рядом с `o_Position`/`o_Angle` и принимает от владельца через события.
- `CCar::net_Spawn()` подхватывает `co->Owner` в `m_net_owner`; `CCar::IsMyCar()`, `m_CarNetUpdates`, `Interpolate()` — сохраняются.

Место кодируется одним байтом в обе стороны: `0` — водитель, `1..6` — пассажирские места в порядке разбора `seats*` из конфига машины. Сервер не сверяет индекс с костями: клиент проверяет его по своему списку `m_passenger_seats`, недоступное место откатывается на водительское. Пересадка применяется через `CCar::ApplySeat()`: за локальный ввод отвечает `SwitchSeat()`, сетевой путь вызывает `ApplySeat()` без сброса ввода.

MP-слой работает как **owner-authoritative + server validation**: клиент, в котором сидит игрок, симулирует машину и отправляет состояние событиями; сервер проверяет, что отправитель является текущим владельцем, хранит копию в `CSE_ALifeCar`, ретранслирует её через `SyncWrite` формата B, а остальные клиенты применяют снимок к чужим машинам. Listen-хост, который сам управляет машиной, продолжает публиковать состояние напрямую из runtime. Вне синхронизации остаются оружие и турели, боезапас, багажник и занятость машины; dedicated-сервер не рассылает `M_UPDATE_OBJECTS`, поэтому основной сценарий — listen-сервер.

### 2.7. Потоки и рендер

- `PhDataUpdate` — только физика, топливо, КПП, двери, руль. Запрещены звук, свет, частицы, UI, Lua и любые вызовы, требующие `!physics_world()->Processing()`.
- Все звуковые/световые/UI-события из физического шага ставятся в очередь `EAsyncCalls` и выполняются в `UpdateCL`/`VisualUpdate` на основном потоке.
- `cam_Update` вызывается только из `UpdateEx`, не из физического шага.
- `renderable_Render` — базовый рендер, турели, 3D-приборы; без Lua и без создания ресурсов.
- `CCar::Draw_3D_UI` вызывается из `CLevel::Render` (xrGame), использует `UIRender`; никаких правок `xrRender`.
- `VisualUpdate` обновляет интерполяцию shell, посадку актёра, звук, HUD, выхлоп, свет, 3D-приборы.
- `UpdateCL` без владельца выполняет `VisualUpdate(90)` и `CScriptEntity::ProcessScripts`; с владельцем — `UpdateEx`.

### 2.8. Физика

- Машина — rigid-body shell, собранный из bone shapes: `P_build_Shell(this, false, &bone_map)`.
- Колёса — Hinge2 (`jtWheel`), двери — Hinge (`jtJoint`).
- Используются `CPHSkeleton`, `CPHUpdateObject`, `CPhysicsShell`, `CPhysicsElement`, `CPhysicsJoint`; изменения в `xrPhysics` не требуются.
- `SetPrefereExactIntegration`, `SetAirResistance`, `set_DynamicLimits`, `ApplySpawnIniToPhysicShell` для `[physics_common]`, `[collide]`, `[animated_object]`.
- `EffectiveGravity`/`PhTune` сохраняют поведение Cars-Ext; двойная гравитация не допускается.
- Гироскопический момент колёс не отключается: эксперимент с `dBodySetGyroscopicMode` удалён, ODE работает по умолчанию.
- `character_scraper` — best-effort: если реализуется на существующих xrPhysics API, включается; иначе пропускается с предупреждением.

### 2.9. Сохранение и загрузка

Новый формат; старые сейвы не поддерживаются.

Сохраняются:

- позиция/угол;
- здоровье машины;
- топливо;
- состояние и здоровье дверей;
- здоровье колёс;
- двигатель вкл/выкл и головные фары;
- выбранный вид камеры (без зума, углов и дистанции);
- активная турель под водителем, если он на ней или управляет ею с места.

Не сохраняются (сбрасываются при загрузке):

- RPM, передача, сцепление;
- боезапас турели и fire mode;
- зум/углы/дистанция камеры, ввод, nitro, частицы, damage particles;
- очередь `m_CarNetUpdates`.

При загрузке: двигатель и фары восстанавливаются, выбранный вид камеры применяется при посадке, активная турель активируется и возвращает позу стрелка; двери/колёса восстановлены, топливо/здоровье восстановлены.

Если меняется layout `CSE_ALifeCar::STATE_*`, поднимается `SPAWN_VERSION`; если только `CCar::save/load`, вводится версия формата CCar. Точный механизм — на этапе реализации; миграция не предусмотрена.

### 2.10. Столкновения с персонажами и мутантами

- Урон от машины считается legacy-путём `CPHMovementControl::UpdateCollisionDamage()` и порогами персонажа `ph_crash_speed_min`/`ph_crash_speed_max`; секция машины может понизить их (`*_lower`) или задать абсолютно (`*_override`).
- Коммит `08e201a72d` добавил отдельное физическое толкание живых персонажей (мутантов и НПС) через `CCar::CarRamCallback()` и `CPHMovementControl::SetCarContact()`. Оно не наносит урон и не заменяет collision damage. `CarRamCallback()` передаёт `min_slide_speed`: для мутанта — `RunNormal`, для `CAI_Stalker` — `free_stand_run_forward` из его `movement_speeds`.
- Коммиты `833126684d` и `85ba872427` добавили боковое скольжение: ось slide строится по ближайшей грани `BoundingBox()` машины, контакт корпуса приоритетен 150 мс, направление удерживается `ram_mutant_slide_lock`/`flip`/`confirm`. `CMovementManager::move_along_path()` передаёт `desired_speed`. Отдельного `StartCarLeave` больше нет: `m_external_push` включён до конца контакта, уход обеспечивается path-скоростью.
- `ApplyCarContact()` хранит желаемую касательную скорость `m_car_slide_tangent` между кадрами и плавно ведёт её к `target_tangent`; физика/трение больше не сбрасывают её каждый кадр. При смене стороны, контакта или истечении контакта значение сбрасывается. Это позволяет slide раскачаться и при лобовом ударе, а не только поддерживать уже существующую касательную.
- Базовая скорость slide имеет нижнюю границу: `RunNormal` для мутанта и `free_stand_run_forward` для NPC. Скорость машины ограничивает только эту нижнюю границу: `effective_min = min(min_slide_speed, car_velocity.magnitude() * 0.5)`. `desired_speed` не ограничивается, затем применяется `ram_mutant_slide_scale`; `path_tangent` также не ограничивается.
- Принудительный slide включается только при `has_intent`: `desired_speed > 0.05`, `path_normal < -0.01`, `car_pushes` или `|current_tangent_speed| > 0.05`. Стоящий/атакующий мутант у припаркованной машины не скользит.
- Начальный толчок с места: если включён двигатель, выбрана передача `drive` и нажата тяга (`fwp`/`bkp`), `CarRamCallback()` передаёт `ram_start_push_speed`, когда направление передачи (`XFORM().k`, для `CurrentTransmission() == 0` инвертируется) совпадает с нормалью контакта. `ApplyCarContact()` использует его как нижнюю границу наружной скорости, пока нормальная скорость машины не превысила `ram_min_speed`; толчок масштабируется `ram_push_scale` и ограничивается `ram_max_push_speed`.
- Параметры slide и начального толчка в секции машины: `ram_mutant_slide_scale` (общий для мутантов и NPC), `ram_mutant_slide_lock`, `ram_mutant_slide_flip`, `ram_mutant_slide_confirm`, `ram_mutant_slide_memory`, `ram_start_push_speed` (по умолчанию `0.5` м/с, диапазон `0..5`).
- Пороги collision damage в м/с задаются четырьмя ключами: `ram_crash_speed_min_lower`/`ram_crash_speed_max_lower` только понижают родные `ph_crash_speed_min/max` персонажа; `ram_crash_speed_min_override`/`ram_crash_speed_max_override` задают абсолютное значение в обе стороны и приоритетнее `_lower`. `-1` означает «не задано». Если задан только `min`, урон растёт до родного (или переопределённого) `max`. Если `max <= min`, `max` поднимается до `min + 1`; предупреждение выводится только при включённом `rs_car_damage_debug`. Для не-машинных столкновений родные пороги не меняются.
- `ram_push_scale` может быть переопределён в секции `[ram_push_scale]` в `vehicles.ltx`. Тип определяется по engine-классу персонажа, поэтому все варианты одного мутанта наследуют значение; если типа нет в таблице, используется `ram_push_scale` машины. `0` отключает push для типа.
- `CPHMovementControl::ValidateCarContact()` вызывается из `CCreature::UpdateCL()` и сбрасывает `m_external_push`, если контакт истёк, а movement update был пропущен.
- Обнуление трения car-контакта и временные console-переменные `ph_mutant_car_*` удалены в `85ba872427`: трение обычное, но по результатам тестов оно не считается проблемой для текущего slide-слоя; slide держится на `ApplyCarContact()`.
- Порог толкания `ram_min_speed` задаётся в м/с и не связан с порогами collision damage; при низкой скорости машина может толкать мутанта, даже если контактная скорость ниже порога урона. Не следует ставить его в `0`: при `car_pushes == true` к нормальной скорости сразу добавляется `ram_separation_bias`, поэтому машина на почти нулевой скорости получит резкий нормальный толчок. Рабочее значение — `0.1` м/с.
- Новый слой работает на ODE (`CPHSimpleCharacter`); `CB3Character` не реализует `SetExternalPush()`, поэтому на Box3D поведение отличается. `CarRamCallback()` по-прежнему только на основном shell, не на scraper.
- Полная таблица параметров, поведение по типам целей и известные риски: `docs/engine/transport-cars-collision.md`.

### 2.11. Отладочная перезагрузка транспорта

`rs_car_reload` (single player, Debug/RelWithDebInfo) пересоздаёт машину под прицелом, чтобы применить правки `vehicles.ltx` и модельного ltx без перезапуска уровня. Команда перечитывает `system.ltx`/`vehicles.ltx`, снимает актуальное состояние через `net_Update`/`ClientSave`/`ClientReceive`, спавнит новую серверную машину с той же секцией и позицией, копирует здоровье, топливо, двигатель, свет, передачу, место, владельца, двери, колёса, кости, флаги PH и очередь взрыва, переспавнивает детей (кроме `CExplosiveRocket`), затем уничтожает старую. Сюжетные машины (`m_story_id` или `m_script_story_ID`) не пересоздаются: дубликат story id недопустим. Новая машина получает `ReloadUserData()` при появлении онлайн по своему id; `visual_name`/`startup_animation` не копируются, чтобы правка `visual` применялась. При ошибке спавна старая машина остаётся целой.

## 3. Ограничения и краевые случаи

### 3.1. Поддерживается

- Полная ходовая модель Cars-Ext: ДВС, КПП/CVT, ABS, дифференциал, подвеска, дрифт, nitro, топливо.
- Колёса, двери, багажник, рекурсивные двери, повреждения колёс/дверей/кузова.
- Турели/оружие/ракеты, несколько слотов `mounted_weapon_definition_N`.
- Модель стрелка на турели (`gunner_place_bone`) с отдельной анимацией стрелка.
- Пять групп света: headlights, stoplights, indoorlights, reverselights, enginelights.
- Выхлоп, nitro/pop-частицы, damage-частицы.
- Взрыв, destroyed-состояние, отложенный fuse, `CPHDestroyable`.
- Звук двигателя/КПП/тормозов/дверей/сигнала; OpenAL/`ref_sound`.
- Пять камер, FOV-эффекты, инерция, свободная камера (пятая доступна только в Debug/RelWithDebInfo). Автодоворот третьей камеры настраивается отладочной командой `rs_car_cam_angle` (0..90, только Debug/RelWithDebInfo).
- Нативный HUD: здоровье, топливо, скорость, RPM, передача, лампы.
- 3D-приборы на костях: speedometer, tachometer, fuel, temp, gear, fan, clock.
- Нативный багажник `CUICarBodyWnd`.
- Текущий Lua API + алиасы Cars-Ext.
- Текущий MP-слой в прежнем объёме плюс синхронизация места, двигателя, света, передачи, здоровья, топлива, дверей и колёс.
- Три текущие машины `carpack`: `veh_zaz968`, `veh_zaz968_2`, `veh_niva_green`.

### 3.2. Не поддерживается (out of scope)

- Полноценная MP-синхронизация оружия/турелей, боезапаса, багажника и занятости машины, а также dedicated-рассылка — отдельная фаза. Место, двигатель, свет, передача, здоровье, топливо, двери и колёса синхронизируются.
- Старые сохранения и миграция.
- `bind_car.script`, `ph_car.script`, `ui_car_buy/ui_car_trunk/ui_car_info`, `la_utils` и прочий LA-скриптовый слой.
- AI-вождение (`ph_car`), патрули, стрельба AI с турели.
- Покупка через UI/диалоги; ремонт и заправка через инвентарь машины реализованы (`repair_item` / `refuel_item` / `refuel_amount` в `vehicles.ltx`).
- FMOD-радио и DSP-плейлист.
- Collision-сферы травы (`Device.m_detcollslots`) и деформация травы.
- 3D UI text/video на костях (`3d_ui_text_*`, `3d_ui_video_*`); в трёх текущих конфигах не используется.
- Полный контент LA: 59 машин, 90 модельных ltx, 350 МБ мешей, 3.4 ГБ текстур.
- Иконки `ui_veh_*`, атласы `ui_trunk_vehicles*`, `string_table_enc_vehicles.xml`.
- `CarConfig`/`CarEditor` как рабочий инструмент; остаются компилируемыми, но нерабочими.
- Правки `xrEngine`, `xrPhysics`, `xrRender`, `xrSound`.
- Lens flare, глобальный `psSoundCarFactor`.
- `DBG_Car.cpp` и отладочные команды — опционально, не критерий приёмки.

### 3.3. Краевые случаи и поведение

| Ситуация | Поведение |
| --- | --- |
| Нет OGF user data / `#include` | Дефолты, предупреждение, машина спавнится с базовым поведением |
| Нет `visual` | Фатальная ошибка спавна, объект не создаётся |
| Нет кости колеса | Колесо пропускается, предупреждение; машина остаётся управляемой на остальных |
| Нет кости двери/багажника | Дверь/багажник пропускается, предупреждение |
| Нет `driver_place` | Посадка невозможна, предупреждение; машина спавнится |
| Нет `transmission_gear_ratio` | Одна передача по умолчанию |
| Нет `[mounted_weapon_definition]` | Турель отсутствует |
| Нет `gunner_place_bone` в турели | Модель остаётся на водительском месте, турель работает как раньше |
| Игрок на турели, первое лицо | Модель скрыта целиком, интерьерное приглушение и `psSoundCarFactor` не применяются |
| Игрок на турели, третье лицо | Модель видна и поворачивается вместе с турелью, звук без салонного приглушения |
| Деактивация турели/выход из машины | Поза стрелка снимается, возвращаются водительские idle |
| Нет `[car_sound]` | Машина без звука |
| Нет `[lights]` | Машина без света |
| `[damage_items]` содержит не колесо/дверь | Предупреждение, запись игнорируется |
| `fuel_tank <= 0` | Расход отключён, предупреждение |
| `reference_radius <= 0` | Защита от деления на ноль, дефолт |
| `max_rpm <= min_rpm` | Клэмп, предупреждение |
| `Device.dwFPS <= 0` | Клэмп инерции камеры |
| Повторный вход/выход | `m_sits_transforms` не растёт; владелец/камера/HUD очищаются |
| Смерть/удаление актёра в машине | `net_Relcase`/`net_Destroy` отсоединяют водителя, без dangling `OwnerActor` |
| Уничтожение машины с водителем | Водитель высаживается/эвакуируется, взрыв, без зависания |
| Save/load в движении | Позиция/здоровье/топливо/двери/колёса восстанавливаются; transient state сбрасывается |
| Старый сейв | Понятная ошибка/отказ загрузки, без краша |
| MP без отчёта владельца | Машина сохраняет последнее известное состояние; вход в пустую машину разрешён, после входа новый владелец присылает отчёт |
| `SyncWrite` > 255 байт | Формат B: `24 + 5·D + 4·W + 16·N`; типовые `D`/`W` дают 60–90 байт, максимум карпака около 100, `StateVec` в FreeMP пуст. Новые поля требуют пересчёта лимита |
| Отсутствующие иконки/локализация | Принято: машина может показывать `Vehicles`/пустую иконку; не блокер |

## 4. Критерии приёмки (Definition of Done)

Проверка — **сборка + ручной прогон**. Unit/integration/benchmarks не обязательны по решению; они могут быть добавлены позже.

### 4.1. Сборка

- [ ] CMake configure/build x64 Debug и Release, `xrGame.dll` собирается без unresolved externals.
- [ ] `IXRAY_MP`/FreeMP-сборка компилируется; текущие `SyncRead/SyncWrite` и `GAME_EVENT_MP_CAR_INPUT` не сломаны.
- [ ] Новый код не использует WinAPI, FMOD, MSVC-only расширения; типы `u32`/`xr_string`/`shared_str`; стиль `.clang-format`.
- [ ] `CarDoors.h`/`CCarDoor` не оставляют висячих включений; CMake видит `car_memory.*`.
- [ ] `CarConfig`/`CarEditor` компилируются (функциональность не проверяется).

### 4.2. Одиночная игра

- [ ] Спавн `veh_zaz968`, `veh_zaz968_2`, `veh_niva_green`; каждая машина создаётся, лог показывает загрузку конфига.
- [ ] Вход/выход водителя; камеры first/chase/free/free2/fixed; актёр скрывается/показывается; HUD появляется/скрывается.
- [ ] Запуск/остановка двигателя, холостой ход, газ, задний ход, нейтраль, ручная/авто/CVT КПП, переключения, stall, limiter.
- [ ] Nitro, расход топлива, пустой бак → двигатель глохнет; `Refuel`/`AddFuel` работают.
- [ ] AWD/RWD, руль, тормоза, ручник, ABS, дифференциал, подвеска, burnout/drift/wheelie.
- [ ] Колёса: звук, частицы, wallmarks, повреждение, два уровня здоровья.
- [ ] Двери: open/close/use/switch, broken handle, spring/lamba/vertical, рекурсивные двери, авто-закрытие.
- [x] Коллизия машины с трупами сохранена; scraper отталкивает персонажей и ragdoll-трупы.
- [x] Анимация водителя включается и выключается сразу по итоговому состоянию руления, включая комбинации клавиш.
- [x] Звук шин останавливается для каждого колеса отдельно; состояние заноса сбрасывается при потере контакта.
- [ ] Багажник: открытие/закрытие, `CUICarBodyWnd`, `trunk_capacity`/`trunk_distance`, `ShowTrunk`/`OpenTrunkBone`/`CloseTrunkBone`/`TrunkBoneWorldPos`.
- [x] Ремонт и заправка из инвентаря машины: `repair_item` / `refuel_item` / `refuel_amount` в `vehicles.ltx`; только когда актёр находится в машине и скорость не выше 1 км/ч; полный ремонт дверей и колёс при каждом использовании; SP, MP-события запланированы.
- [ ] Свет: headlights/stoplights/reverselights/indoorlights/enginelights; переключение; свечение; отсутствие flare не считается багом.
- [ ] Турель: активация, наведение, fire, auto fire, боезапас, ракеты (если есть в конфиге); машина без турели работает. Турель с `gunner_place_bone`: модель стоит у основания, поворачивается с башней, видна в третьем лице и скрыта в первом; камеры третьего лица облетают турель с учётом `cam_pos_rel_look` (и без `gunner_place_bone` — от кости поворота турели); неизвестный цикл `gunner_anim` попадает в лог; возврат на водительское место восстанавливает позу; активная турель и вид камеры переживают save/load. Отдача видна только камерой: при стрельбе очередь ствол остаётся на точке прицеливания, камера после каждого выстрела возвращается к прежнему углу и не уводит прицел вверх.
- [ ] Урон: кузов/колесо/дверь; уровни повреждений; damage particles; взрыв; destroyed; водитель не застревает.
- [ ] Звук: engine start/stop/idle/drive, transmission, gas/brake/valve/turbo/decel/heavy/blower/nitro/whine/horn/pop, двери; интерьерная громкость.
- [ ] HUD: здоровье, топливо, скорость, RPM, передача, лампы; 3D-приборы (speedometer/tachometer/fuel/temp/gear/clock) анимируются.
- [x] Прицел в машине скрыт, пока не активна турель с оружием.
- [ ] Save/load: позиция, здоровье, топливо, двери, колёса; transient state сброшен; старый сейв отклонён.
- [ ] Lua: текущий API и алиасы; `ph_minigun`-подобный сценарий турели; `usable_bones`; `on_use_trunk` при наличии.
- [ ] Краевые конфиги: удалить `[car_sound]`, `[lights]`, `[mounted_weapon_definition]`, `[damage_particles]`, `[transmission_gear_ratio]` по одному; машина спавнится, пишет предупреждения, не падает.
- [ ] Удалить/переименовать кость колеса/двери; подсистема отключается, машина спавнится.
- [ ] 10-минутный прогон с 3 машинами, светом, турелью и частицами: без крашей, зависаний и утечек; нет `R_ASSERT`/`VERIFY`/`BEER`.
- [ ] Регрессия: актор, инвентарь, оружие, стационарные holder'ы, `CUICarBodyWnd`, `cast_car()`-вызовы работают как до изменений.

### 4.3. MP-сборка

- [ ] FreeMP-сборка запускается; машина спавнится; `SyncRead/SyncWrite` передают двигатель, свет, владельца, передачу, место, здоровье, топливо, двери, колёса и позиции физики.
- [ ] `GAME_EVENT_MP_CAR_INPUT` доходит до сервера; ввод применяется только от владельца машины.
- [ ] Пересадка водителя и пассажира видна остальным клиентам: сервер получает место событием `GAME_EVENT_MP_CAR_SEAT` (владелец → `ApplyReportedSeat`), публикует его в `CSE_ALifeCar::Seat` через `shedule_Update`, ретранслирует через `SyncWrite`, клиенты применяют `ApplySeat`.
- [ ] Состояние машины видно остальным клиентам: владелец раз в 200 мс отправляет `GAME_EVENT_MP_CAR_STATE`, сервер проверяет владельца, пишет `CSE_ALifeCar` и ретранслирует форматом B; чужие клиенты применяют здоровье, топливо, двери и колёса только при изменении и не перезаписывают управляемую машину.
- [ ] События ввода, места и состояния не принимаются от чужого клиента; выход `0xFF` принимается только от владельца; сервер доверяет индексу места в диапазоне `0..MaxSeatIndex`, но не сверяет его с костями.
- [ ] Оружие, турели, боезапас, багажник и занятость машины в сеть не отправляются; dedicated-сервер и listen-хост вне рассылки остаются документированными ограничениями.

### 4.4. Документация и отклонения

- [ ] Заполнен реестр отклонений от Cars-Ext: FMOD-радио, lens flare, глобальный sound factor, grass collision, 3D text/video, AI/purchase/repair UI, passenger seats, старые сейвы, иконки/локализация.
- [ ] В логе нет ошибок missing texture, кроме принятых иконок.
- [ ] Известные ограничения MP и контента описаны в отчёте.

## 5. Риски и открытые вопросы

1. **MP-фаза** — owner-authoritative синхронизация ходового состояния реализована для listen-сервера; оружие/турели, багажник, занятость и dedicated-рассылка остаются техническим долгом.
2. **Слияние `XREFLECT` и Cars-Ext** — возможны конфликты имён/перегрузок `Action`/`SetParam`; требует аккуратного маппинга.
3. **Отсутствующие LA API** — `psSoundCarFactor`, `HUD().Add_LensFlare`, `roll_lock`, `Draw_3D_UI`; часть реализуется в xrGame, часть упрощается.
4. **Физика** — ODE IXRAY может дать отличные от LA ощущения; отклонения фиксируются, а не маскируются.
5. **Контент** — `veh_niva_green` без `inv_name`/`icon`; `veh_zaz968_2` использует тот же ltx, что и `veh_zaz968`; `kamaz`/`super_niva` не подключены.
6. **Сеть** — `SyncWrite` ограничен 255 байтами; формат B с новыми полями считается как `24 + 5·D + 4·W + 16·N`, для типовой машины занимает 60–90 байт и около 100 на самом насыщенном конфиге, но каждое следующее поле требует пересчёта.
7. **Сохранения** — старые сейвы несовместимы; это осознанное решение.
8. **Редактор** — `CarConfig`/`CarEditor` остаются нерабочими; при поломке компиляции допускается минимальный shim, но не развитие функциональности.
