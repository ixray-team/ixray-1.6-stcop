# Прогресс переноса транспорта Cars-Ext

- Дата: 2026-11-01
- Обновлено: 2026-12-06
- Ветка: `develop` (порт в основной линии; историческая ветка `feature/transport-cars-ext`)
- Последний коммит: `fd21d3eab2`
- Спецификация: `docs/engine/transport-cars-ext-spec.md`
- План: `docs/engine/transport-cars-ext-plan.md`
- Столкновения и таран: `docs/engine/transport-cars-collision.md`

## Отключение анимации руления — 2026-12-30

- Добавлен `driver_steering_animation` в модельную `[animations]`, в Car Pack задано `true` в `[veh_base_animations]`. Без ключа также `true`; отдельная модель переопределяет наследуемое значение.
- При `false` водитель использует steering idle вместо левого/правого цикла. Руки от первого лица получают нулевой угол и нейтральную bind-трансформацию руля: одного нулевого угла недостаточно, поскольку IK иначе продолжает следовать вращающейся кости. Физика, визуальный руль/колёса, переключение передач и позы оружия/турели не отключаются.
- Сборка и игра не запускались. Проверить `true`, `false` и отсутствие ключа; оба направления и полный выворот; старый/новый набор; первое/третье лицо; смену аутфита на вывернутом руле; КПП и повторный вход; личное оружие с отключённым ограничением управления; пассажира и турель. При `false` руки не должны поворачиваться за рулём, при `true` остаются прежние руление и перехваты.

## Ограничение управления при личном оружии — 2026-12-30

- В секции машины (`vehicles.ltx`) добавлен `personal_weapon_restrict_driver_controls`, по умолчанию `true`. Пока водитель держит разрешённое личное оружие вне турели, заблокированы руль, ручная КПП, двигатель, нитро, сигнал и свет. Газ, тормоз/задний ход и ручник сохранены, как и автоматическая КПП, оружие, обзор и выход.
- Фильтр применяется к press/hold клавиатуры, кнопкам и рулевой оси геймпада. Release не блокируется. При входе в ограничение снимаются старые рулевая команда, помощь повороту, нитро, сигнал и удержание ручной КПП без изменения педалей.
- Сборка и игра не запускались. Проверить: доставание на зажатом руле/сигнале/нитро; обе педали и ручник; отсутствие pivot; клавиатуру и геймпад; убирание оружия; `false` и отсутствующий ключ; пассажира и переход на турель. Уже отменённые команды требуют нового ввода (руль также восстанавливается обычным hold после убирания оружия).

## Текущий статус

Порт Cars-Ext завершён и находится в `develop`. Базовые подсистемы (физика, колёса, двери, турели, свет, звук, камеры, HUD, Lua, save/load, MP-слой) перенесены; сейчас идёт поздняя стабилизация и закрытие ручных проверок. В документ добавлены этапы 127–132: анимация водителя и рук, поведение handbrake/drift, slip-факторы в воздухе, примятая трава, отсутствующие кости дверей и следы колёс на малой скорости. Открытые направления перечислены в разделе «Оставшиеся работы».

## Этап A — завершён

- Ветка создана от `develop` (`c005ee2e3`).
- Baseline `RelWithDebInfo`, `Debug`, `Release` собран.
- Зафиксированы хеши трёх OGF/ltx и `SPAWN_VERSION=135`.
- Подготовлен тестовый стенд `build/bin/<Config>` с junction'ами на `H:\IXRAY`.
- Baseline-документ: `docs/engine/transport-cars-ext-baseline.md`.

## Этап B — компиляционный checkpoint

`xrGame` Debug собирается. Перенесены:

- `Car.h`, `Car.cpp`, `CarWheels.cpp`, `CarDoors.cpp`, `CarLights.*`, `CarWeapon.*`, `CarSound.cpp`, `CarInput.cpp`, `CarExhaust.cpp`, `CarTireEffects.cpp`, `CarDebugInfo.cpp`, `CarNetwork.cpp`, `CarFuel.cpp`, `CarEngine.cpp`, `CarDamageParticles.*`, `CarCameras.cpp`;
- `car_memory.*`;
- интеграционные правки `holder_custom.h`, `cameralook.h`, `RocketLauncher.h`, `UICarPanel.h`, `CMakeLists.txt`.

Сохранены:

- `XREFLECT`-контракт `CCar`, включая `fuel`, `fuel_tank`, `add_fuel`, `Action`, `SetParam`, `HasWeapon`, `CanHit`, `FireDirDiff`, `IsObjectVisible`, `CurrentVel`, `GetfHealth`, `SetfHealth`, `SetExplodeTime`, `ExplodeTime`, `CarExplode`;
- новые Lua-алиасы: `GetFuel`, `Refuel`, `ShowTrunk`, `OpenTrunkBone`, `CloseTrunkBone`, `TrunkBoneWorldPos`;
- `CCar.eWpn*`-константы;
- MP-методы `IsMyCar`, `SyncRead`, `SyncWrite`, `m_CarNetUpdates`, `Interpolate`;
- `GAME_EVENT_MP_CAR_INPUT` в `CarInput.cpp`;
- `TryTrunk`/`TryUsableBones` и нативный багажник.

## Отклонения и совместимые правки

| Отклонение/правка | Причина |
| --- | --- |
| `CPhysicsJoint::GetDJoint()` добавлен как non-pure accessor | Cars-Ext активно использует ODE joint ID; IXRAY скрывал метод в `CPHJoint` |
| `CPhysicsElement::get_body()` добавлен как non-pure accessor | То же для ODE body ID |
| `CRocketLauncher::getRocketCount/getCurrentRocket/dropCurrentRocket` сделаны public | `CCarWeapon` не является наследником `CRocketLauncher` |
| `CHolderCustom::Owner/OwnerActor` сделаны public | `car_memory` использует их |
| `CCar` наследует `CRocketLauncher` | Требуется для ракет Cars-Ext |
| FMOD-радио удалено | Решение: без FMOD |
| Lens flare отключён | Нет `HUD().Add_LensFlare`; остаются light/glow |
| 3D text/video UI удалён | В трёх конфигах не используется; 3D-приборы остаются |
| Экранная отрисовка стрелок приборов удалена | Используются повороты gauge-костей; UI API IXRAY отличается |
| `CPHActivationShape` в `RestoreNetState` не используется | Класс не экспортируется из `xrPhysics.dll`. Попытка использовать экспортируемый `ActivateShapePhysShellHolder` привела к вылету в `CODEGeom::geometry_bt()` (`m_geom_transform == nullptr`) при загрузке сейва с машиной, поэтому восстановление идёт без penetration-разрешения |
| `default_l_scale`/`default_w_scale` заменены на `1.01f` | Символы не экспортируются из `xrPhysics.dll` |
| `ph_world` заменён на `physics_world()` | Символ не экспортируется |
| `TDamageManager` вместо `CDamageManager` | компонент IXRAY |
| `TParticlesPlayer`-компонент вместо `StartParticles`/`StopParticles` | компонент IXRAY |
| `CPHContact` вместо `dContact` в callbacks | IXRAY physics API |
| `CarWeapon` адаптирован под `CShootingObject` IXRAY | Поля/методы LA (`fTime`, `Light_Create`, `StartShotParticles`, rocket-by-section) отсутствуют |
| `m_transmission_stage` (`0/1/2/10/20`) заменён на `ETransmissionStage` (`Drive`/`SwitchUp`/`SwitchDown`) | Убраны магические числа. Промежуточные состояния 1/2 стали параметром `SwitchRequest` у `Transmission()`; проверки `< 10`, `>= 10`, `> 2` заменены на `IsTransmissionSwitching()`, а `rs_car_info` показывает имя состояния |

## Текущий runtime-статус

- `xrEngine.exe` и `xrGame` Debug/Release собираются без ошибок; предупреждения в `Car.cpp` устранены.
- Autotest `start server(jupiter/single/alife/new) client(localhost)` без спавна машины: PASS.
- Autotest со спавном каждой из трёх машин (`veh_zaz968`, `veh_zaz968_2`, `veh_niva_green`), 300 кадров после прогрева: `errors=0`, PASS.
- Для загрузки уровня потребовался `gamedata/spawns/jupiter.spawn`; он создан как копия `all.spawn` в тестовом game data (вне репозитория, `gamedata/spawns` исключён из git).
- Спавн машины в точке актёра приводил к гибели актёра и авто-загрузке; тестовый спавн перенесён на 8 м вперёд. Это особенность теста, не дефект машины.

### Исправления, найденные runtime-прогоном

| Проблема | Исправление |
| --- | --- |
| Падение `GetGlobalTransformDynamic` после спавна | Двери при инициализации деактивируют ODE-элементы (body уничтожается). ODE-реализация `CPHElement::GetGlobalTransformDynamic` теперь пропускает элемент без body, как Box3D; `CPHShell::GetGlobalTransformDynamic` выбирает корнем элемент с body |
| `load/save mismatch` для `veh_zaz968` | `CSE_ALifeCar` получил `fuel`; `data_load`/`data_save` читают и пишут его. `CCar::net_Spawn` берёт `m_fuel` из серверной сущности |
| `Object exceeds limit of 24 renderable parts/materials` | Лимит отладочной проверки в R4 light shadows поднят до 128 под детализированные модели машин |
| Отсутствующие партиклы нитро/выхлопа | Пустые имена и отсутствующие эффекты теперь безопасно пропускаются |
| Ошибки `C4804`/`C4715` | Исправлено сравнение `CurrentTransmission()` и добавлены возвраты в `WheelsGetSpring`/`WheelsGetDamping` |

### Проверка Lua-контракта

В рантайме через `cast_Car()` проверено: `GetFuel`, `fuel_tank`, `Refuel`, `HasWeapon`, `CanHit`, `FireDirDiff`, `TrunkBoneWorldPos`, `OpenTrunkBone`, `CloseTrunkBone` — ошибок Lua нет, значения корректны (топливо 40/40, координаты багажника возвращаются).

### Гейт C: исправление посадки в машину

Ручная проверка выявила: двери открываются/закрываются, но актёр не садится. Причины и исправления:

| Проблема | Исправление |
| --- | --- |
| `closed_door_form_in_object` хранил мировой трансформ элемента, а затем умножался на `XFORM()` (двойное преобразование) | Форма закрытой двери сохраняется в локальных координатах машины (`inverse(XFORM) * door_transform`) |
| `IsInArea` Cars-Ext требует нахождения камеры в узком секторе между плоскостями двери; камера IXRAY туда не попадает | `CanEnter` проверяет `TestPass` от камеры и от средней точки тела (как рабочий baseline IXRAY; см. этап 162); отклонение задокументировано в коде |
| `TryTrunk` срабатывал по любому попаданию луча, в том числе сквозь открытую боковую дверь | Учитывается только ближайшее попадание (`OPT_ONLYNEAREST`), дистанция 2 м |
| `IsDistOfSight` использовал глобальную камеру вместо переданной позиции взаимодействия | Метод принимает `pos`; вызовы передают позицию из `Use`/`UpdateRecursiveDoors` |

Дополнительно, из автоматического smoke входа/выхода:

| Проблема | Исправление |
| --- | --- |
| `CObjectContactCallback::Add`: `callback != c` при повторном входе в машину | Добавление object-contact callback сделано идемпотентным |
| `_vector3::normalize` на нулевых векторах после detach/в покое | Добавлен `safe_normalize`; им заменены нормализации скорости, подвески, дверей и камерных направлений в `Car.cpp`/`CarDoors.cpp` |

Автоматический smoke: `Use` → `attach_vehicle` → `detach_vehicle`, 300 кадров, `errors=0`, PASS.

### Гейт C: камера и управление

| Проблема | Исправление |
| --- | --- |
| После входа камера остаётся на месте: `CCar::UpdateEx` нигде не вызывался | В `CActor::UpdateCL` добавлен вызов `m_holder->UpdateEx(currentFOV())`, как в LA; камера машины обновляется через `CCar::cam_Update` |
| Сигнал на `show_detector`, двигатель не запускается | Сигнал перенесён на `kDROP` (press/release/hold); запуск двигателя добавлен на `kDETECTOR` (`show_detector`); привязка `kENGINE` сохранена |
| Изнутри нельзя открыть дверь и выйти | `GetNearestBone` больше не требует начального попадания луча в одностороннюю коллизию машины: изнутри кости сканируются напрямую. Из первого лица наведение на дверь открывает/закрывает её, наведение на свободное пространство проёма — выход (как в LA) |
| Вылет при выходе от 3-го лица, если дверь уже открыта | `CActor::use_Vehicle` повторно проверяет `m_holder` перед `Use` (как в LA): `Use` может синхронно выполнить `detach_Vehicle` и обнулить `m_holder` |
| Снаружи при приоткрытой двери игрок садился вместо закрытия | Наведение на дверь (`GetNearestDoor`) теперь обрабатывается до `Enter`: дверь открывается/закрывается, посадка — только через свободное пространство проёма |
| Сигнал не играет на `drop` (`kG`) | `get_binded_action(kG)` возвращал посторонний id 154; для машин ввод резолвит `kDROP`/`kDETECTOR` через `is_binded`, включая press/release/hold |
| При входе в 3-м лице модель актёра не появлялась до смены камеры | Видимость актёра теперь выставляется по целевой камере (`type != EctFirstCam`), а не по предыдущей |
| Багажник открывался сразу с инвентарём либо закрывался повторным нажатием | Первое использование открывает багажник без UI; повторное на открытом — инвентарь; закрытие инвентаря вызывает `CloseTrunkBone()` и багажник закрывается |
| Предметы не переносились в багажник: зависали в воздухе | Cars-Ext `CCar::OnEvent` не обрабатывал `GE_TRADE_BUY`/`GE_TRADE_SELL`. Добавлена обработка (как в baseline IXRAY), перенос в машину и обратно проверен по `parent_id` |
| Камера при выходе кратко показывала старое место | В `CActor::detach_Vehicle` актёр сразу ставится в `ExitPosition()`, затем обновляются движение и `cam_Set(eacFirstEye)` — без кадра со старой позицией |
| `use_distance` из ltx машины не влиял на открытие двери/багажника | Дистанция двери проверяется через `IsDistOfSight(pos)` до переключения; `TryTrunk` использует `dist_to_door_avlbl` секции `trunk_bone` из ltx модели |
| `trunk_distance`/`has_trunk` читались из pSettings (`vehicles.ltx`) | Чтение `trunk_distance` удалено вместе с полем; `has_trunk` в коде отсутствует. Параметры берутся из секции кости в ltx машины |
| Переключение передач срабатывало дважды и путалось с другими действиями | Управление машиной вынесено в отдельную группу `agTransport`: `boost`, `signal`, `turn_engine`, `brake`, `transmission_up`, `transmission_down`. В машине действия этой группы имеют приоритет над `agDefault`, поэтому `accel`/`crouch`/`jump`/`show_detector`/`sprint_toggle`/`drop` больше не дублируют передачи, двигатель, тормоз, ускорение и звуковой сигнал |
| Нет `rs_car_info` из LA | `rs_car_info 1` показывает скорость, передачу, обороты двигателя, топливо и другие параметры машины. Высота букв и шаг строк в колонках машины и колёс, включая список звуков, составляют 2/3 от обычных при той же ширине текста. |
| Нет следов колёс (wallmark) из LA | В stock `gamemtl.xr` у пар `objects\car_wheel` с поверхностями пустые `CollideMarks`. Добавлены отдельные массивы `wm_tire_trail_1`, `wm_tire_trail_dirt_1`, `wm_tire_trail_grass_1` (переопределяются через `tire_trail_wallmark_name*` в `vehicles.ltx`) и выбор текстуры по материалу поверхности; если у material pair есть свои метки, используются они. В `vehicles.ltx` прописаны `tire_trail_wallmark_name*`, `tire_trail_similars`, `tire_trail_notsimilars`, `tire_trails` и `tire_trail_wallmark_size` |
| В `rs_car_info` не было данных по колёсам | Добавлена LA-панель по каждому активному колесу: состояние, линейная/угловая скорость, torque/diff, скорости и углы руления, тормозной момент, friction/slip/spring/damping, traction и ABS. Колонки по два колеса, как в LA |
| Звуки колёс брались из `gamemtl.xr` (человеческие шаги) | Добавлена загрузка `tire_sound_*` и `tire_skid_sound_*` из `vehicles.ltx` с LA-дефолтами (`car\wheel_road/dirt/grass/water`, `car\handbrake`, `car\dirt_skid`). Для каждой поверхности можно задать свой loop-звук и свой skid-звук. Fallback на `StepSounds`/`CollideSounds` material pair полностью убран, чтобы человеческие шаги не попадали в звук машины; water-skid по умолчанию `car\dirt_skid` |
| В глубокой воде слышны шаги персонажа | Основная причина: при пересечении колесом/кузовом поверхности воды physics contact (`physics_game.cpp`) играл `CollideSounds` пары water/car, а это human-шаги. Теперь для объектов `veh_*` liquid-contact звук пропускается. Дополнительно убран fallback колёсных звуков на material pair. Ранние попытки через actor step manager оказались не причиной и убраны |
| Нет консольных команд ремонта/заправки машины | Добавлены `rs_car_repair` и `rs_car_refuel`; работают только когда актёр сидит в машине |
| Урон от `collision_damage` не проходил | В `CPHCollisionDamageReceiver::CollisionHit` был жёстко зашит порог 5.0, а `collision_hit_threshold` из модели не читался. Добавлен настраиваемый порог; `CCar::Init` читает его из `car_definition` (по умолчанию 1.0 для моделей без ключа). Это отсекает слабые контакты, но не является причиной полного отсутствия урона |
| Урон не проходил при ударах о землю, стены и другую статику | `CollisionHit` отправлял `GE_HIT` с `whoID = source_id`; для статической геометрии источник — `ALife::INVALID_OBJECT_ID`, и single-player сервер отбрасывал такое событие до `CCar::Hit`. Теперь при невалидном источнике в `whoID` подставляется ID самой машины (как в LA), а исходный источник остаётся в `weaponID`. Удары о другие объекты по-прежнему сохраняют корректного инициатора |
| После загрузки сохранения, сделанного с взглядом на юг, езда вперёд/назад инвертировалась | В `CActor::on_requested_spawn` после `attach_Vehicle` восстанавливается `r_torso.yaw` из `car->XFORM().getXYZi(xyz)`, как в LA. LA-позиционирование через `ActivateShapePhysShellHolder` не переносится: оно вызывает вылет при загрузке сейва с машиной |
| После загрузки сейва машина ехала назад при переднем ходе | `SWheelDrive::Init` вычислял `pos_fvd` из `element->mXFORM.k.x`; этот transform уже повёрнут вместе с машиной, поэтому при yaw π знак менялся. Теперь используется bind-space ориентация `bones_bind_forms[bone_id].k.x`, не зависящая от мирового поворота |
| Детектор оставался в руках при посадке в машину | В `CActor::attach_Vehicle` после `SetWeaponHideState(INV_STATE_BLOCK_ALL, true)` текущий `CCustomDevice` при необходимости переводится в `HideDetector(true, true)`. Это повторяет явное скрытие детектора из LA `CInventory::SetSlotsBlocked` |
| Фонарь не выключался при посадке и не следовал за машиной | При посадке `CTorch::Switch(false)`. При `kTORCH` и `[lights] torchlight = true` фонарь переключается вместе с фарами через `CActor::UseTorch`. В `CTorch::UpdateCL` направление берётся из камеры машины в первом лице или из матрицы кузова в остальных камерах |
| Первый выход после загрузки сейва с машиной: урон и отскок | В `CActor::detach_Vehicle` после `detach_Actor` персонаж создаётся/позиционируется в точке выхода и повторно активируется `ActivateBoxDynamic(0)`, как в LA. Без второго шага character оставался внутри оболочки машины |
| Багажник не всегда открывался сбоку | `TryTrunk` использует `GetNearestBone(..., trunk_test=true)`: кость багажника находится сканированием костей и trunk-лучом, поэтому работает сбоку, но не срабатывает при наведении на другую дверь или кузов. Дистанция ограничена `use_distance` из ltx |
| Зум камеры машины не работал через `cam_zoom_in`/`cam_zoom_out` и колесо | Зум идёт через `CCameraBase::Move(kCAM_ZOOM_IN/OUT)`: у `CCameraLook` меняется `dist`, поэтому камера приближается/отдаляется, FOV не меняется. `kCAM_ZOOM_IN/OUT` обрабатываются в `OnKeyboardHold`, колесо — через `CActor::IR_OnMouseWheel` → `CCar::OnMouseWheel` (10 шагов, как у актёрской камеры) |
| Нет команды `rs_car_steer_factor` | Добавлена консольная команда `rs_car_steer_factor` (0.5–3.0), управляющая глобальным `rs_car_steer_factor` из `cb_Steer_factor` |
| Нет отдельного бессмертия машины | Добавлена команда `rs_car_god` и глобальный `rs_car_god`. При включённом флаге и актёре внутри машины `CCar::Hit`, `ChangeCondition` и `CarExplode` игнорируют урон/взрыв. `g_god` с этой командой не связан |
| Отсутствующая/пустая модель из `[destroyed]` вызывает fatal error | `CPHDestroyable::GenSpawnReplace` проверяет наличие OGF через `FS.exist` и наличие physics shapes у скелета. При отсутствии пишет `! [destroyed] ...` в лог и пропускает spawn, не прерывая игру |
| Вылет при таране одной машины другой в `CKinematics::CalculateWallmarks` | Следы колёс создавались как skeleton wallmarks на динамическом объекте (другой машине) и могли пережить его visual. Теперь следы колёс ставятся только на статическую геометрию; в R4 `CalculateWallmarks` добавлена защита от null и удаление просроченных меток |
| `anim kils bone matrix` при спавне `veh_brdm_nogun` | У BRDM bind-матрица `left_caliper`/`right_caliper` и трансформ передней оси почти компенсируются, и произведение матриц уходит в субнормальные значения (`7.3e-40`, `-1.8e-43`). `_valid` считает денормали невалидными, поэтому срабатывал assert. В R4 `CLBone` субнормальные элементы матрицы теперь сбрасываются в 0 перед проверкой (только в конфигурациях, где проверка активна); NaN и Inf по-прежнему обнаруживаются |
| Вылет `can not deactivate physics character shell during physics processing` при выходе из машины/загрузке сейва | `CCar::PhDataUpdate` вызывал `CActor::detach_Vehicle()` внутри шага физики. Если `ActivateBoxDynamic` не удавался, `DestroyCharacter` пытался удалить физическую оболочку персонажа во время `CPHWorld::Step` и срабатывал assert. Выход перенесён в `CCar::UpdateCL`; задержка 400 мс после открытия двери реализована через `m_exit_car_time`, без отдельного потока с сырым указателем на машину |
| Эффекты повреждения машины не убирались при ремонте | `CDamagableItem::HitEffect` применял только уровни урона, но не понижал `m_level_applied` при росте здоровья. Добавлен `CCar::UpdateDamageEffects`, который при ремонте вызывает `ApplyDamage` для нового уровня; `ApplyDamage` теперь останавливает `car_damage_particles2` при уровне ниже 2 и `car_damage_particles1` при уровне ниже 1. `CCarDamageParticles` хранит состояние Play/Stop и не запускает/не останавливает эффект повторно |
| Громкость двигателя проседала при нажатии на газ | `snd_engine` в `UpdateDrive` останавливался через `stop_deffered` на холостом ходу. В новом звуковом микшере `stop_deffered` растягивал затухание на весь остаток файла, поэтому при возврате газа громкость сначала падала и только после остановки слота восстанавливалась. Основной loop двигателя теперь остаётся играть на нулевой громкости, а отложенная остановка в микшере делает короткий фейд (~100 мс), как в LA |
| Детектор снова появлялся в машине | Принудительное скрытие при посадке теперь сбрасывает `m_bNeedActivation`, а `CCustomDevice::ShowDetector` и `switch_device` не работают, пока `CActor::Holder()` не пуст. Это закрывает восстановление детектора через `OnMovementChanged`, горячую клавишу, UI и Lua. `need_restore_detector` по-прежнему выставляется при посадке |
| Звуки тяжёлого дыхания/кровотечения не прекращались в машине после лечения | В `CActor::shedule_Update` при `m_holder` был ранний `return` до блока обновления звуков, поэтому в машине циклы не обновлялись вообще. Логика вынесена в `CActor::UpdateWoundedSounds()` и вызывается как в ветке `m_holder`, так и в обычном пути. Теперь в машине дыхание играет при низком здоровье/хромоте и останавливается после лечения |
| `steer_boost` всегда показывал 0 в `rs_car_info` при езде | `CCar::OnKeyboardHold` сбрасывал `m_steer_boost` в начале каждого вызова, а `KeyboardUpdate` присылает hold для всех зажатых клавиш. Клавиша газа/другая клавиша с большим DIK обрабатывалась после A/D и обнуляла значение. Сброс перенесён на кадр через `m_steer_boost_frame`; сам импульс применяется через локальное значение steering-вызова, поэтому удержание газа не применяет boost повторно. При одновременно зажатых `kL_STRAFE` и `kR_STRAFE` boost не применяется. `UpdateCL` очищает устаревшее значение, если ввода руления в кадре не было |
| `steer_spin_boost` показывался на скорости, где не применялся | В `CCar::DrawCarInfo` выводятся только фактически активные значения: `steer_boost` при `GetSpeedKmH() > 10` и без `b_burnout`, `spin_boost` при `GetSpeedKmH() <= 10` и `b_burnout`. Неактивное значение отображается как `0`, сырое значение берётся только из текущего кадра |
| `torque_by_engine` и `breaking_torque` всегда показывали одинаковые значения | Оба читали один параметр ODE `dParamFMax2`: у hinge2 один мотор оси привода, поэтому момент двигателя и тормозной момент не могут действовать одновременно. Теперь `SWheelDrive::UpdatePower` пишет запрошенный момент двигателя в `SWheel::EngineTorque`, а `SWheelBreak::Break`/`HandBreak` — тормозной в `SWheel::BrakeTorque`; оба поля сбрасываются в начале `PhDataUpdate`. Фактически применённый лимит по-прежнему виден в новой строке `applied_torque_limit` (это и есть `dParamFMax2`) |
| Колесо без контакта с землёй раскручивалось двигателем и не тормозилось | В `CCar::PhDataUpdate` для колеса с `collision_params.traction == false` (нет контакта дольше 50 мс) и без торможения вызывается `SWheel::Neutral()`: мотор привода получает цель `0` и силу `m_axle_friction`, поэтому `axle_friction` работает и в воздухе. Флаг `SWheel::AirborneFriction` запоминает это состояние; при восстановлении контакта `SWheelDrive::Drive()` возвращает мотору цель скорости привода, иначе нулевая цель тормозила бы колесо после приземления. При активных тормозах `Neutral()` не вызывается, так как тормозной момент сильнее |
| Нет LA-логики удара по двигателю машины в аномалии | Восстановлен `CCar::HitEngine` и `m_hit_engine_time`, проверка в `UpdatePower`. `CMosquitoBald` вызывает `HitEngine` из `Affect`, если у машины `hit_stall_threshold != 0`. `HitEngine` не меняет мощность/обороты первые 1000 мс после запуска двигателя; физический импульс при этом применяется. Урон кузову считается как `power * (mass / 1000) * hit_anomaly_scale`, после чего `CCar::Hit` применяет `strike_immunity` так же, как для collision damage. `hit_anomaly_scale` читается из `vehicles.ltx` и по умолчанию равен 1. Машины исключены из `ShouldIgnoreObject` для `disable_time`. В `CCar::Hit` добавлена проверка `hit_stall_threshold`: сильный неаномальный удар вызывает `Stall()`. Физический импульс обрабатывает `CPhysicsShellHolder::PHHit(SHit&)` |

Примечание: при тесте перемещения машины обнаружено отсутствие модели разрушения `physics\vehicles\veh_empty.ogf`; это относится к будущему блоку destruction, не к текущему переносу.

Autotest LA-сценария: посадка → `Use` в дверь (открыть) → `Use` в дверь (закрыть) → `Use` в дверь (открыть) → `Use` в свободный проём (выход), `errors=0`, PASS.

Autotest attach/detach с обновлением камеры: 300 кадров, `errors=0`, PASS.

Autotest следов колёс: текстуры `wm_tire_trail_1/_dirt_1/_grass_1` загружаются, вызов `add_StaticWallmark` выполняется через отдельные массивы (в stock `gamemtl.xr` метки для `objects\car_wheel` пустые), `errors=0`, PASS.

Autotest `rs_car_info 1` с посадкой в машину: панель по каждому колесу отрисовывается 190 кадров, loop-звуки `wheel_road/dirt/grass/water` и skid-звуки `handbrake` для road, `dirt_skid` для dirt/grass/water создаются, `errors=0`, PASS.

Autotest `steer_boost`: при вызове hold для A/D и W в одном кадре значение остаётся ненулевым (`-0.099` для A), при следующем кадре только с W сбрасывается в `0`. До исправления W после A обнулял boost. `errors=0`, PASS.

Autotest удара о статику: `veh_zaz968` сброшен с 18 м в стороне от актёра — health 1.0 → 0.246, PASS. Для машины с актёром внутри урон также доходит до `CCar::Hit`; ограничение — отсутствующая модель `veh_empty` при разрушении.

Autotest фонаря: включённый `device_torch` выключается при посадке в машину (`torch_enabled()` было `true`, стало `false`), `errors=0`, PASS.

Autotest детектора: `detector_simple` в руках (`state=eShowing`) после посадки в машину уходит в `state=eHidden`, `errors=0`, PASS.

Autotest детектора после усиления защиты: `state=1 (eShowing)` → посадка → `state=2 (eHiding)`; вызов `db.actor:switch_detector()` внутри машины состояние не меняет; после выхода `state=3 (eHidden)`, `errors=0`, PASS.

Autotest звуков ранения в машине: health `0.05` → тяжёлое дыхание играет; `set_health_ex(1.0)` при `IsLimping() = false` → дыхание останавливается, `holder=true`; повторное понижение здоровья → снова играет. `errors=0`, PASS.

`CMosquitoBald` проверен сборкой Debug/Release/RelWithDebInfo; отдельный runtime-тест с зоной не выполнялся. `hit_anomaly_scale` читается из секции машины в `vehicles.ltx`, значение по умолчанию — 1.

Autotest `hit_stall_threshold`: `veh_niva_green` с запущенным двигателем (`engine=true`), удар `power=10`, `type=strike` → `engine=false`, health 1.0 → 0.84; слабый удар `power=0.5` двигатель не заглушил. `errors=0`, PASS.

Autotest задержки `HitEngine`: сразу после запуска `m_hit_engine_time = 0`; первый допустимый урон двигателю — через ~1039 мс, двигатель остаётся запущенным. `errors=0`, PASS.

Autotest сохранения и загрузки сейва с машиной: `errors=0`, PASS.

Autotest трансмиссии: машина сохранена повёрнутой на юг (`yaw≈π`). Перед сохранением передний ход давал `dot(CurrentVel, XFORM.k)` +2.34/+4.78, после загрузки +2.42/+4.62 — направление сохранилось.

Autotest выхода после загрузки сейва с машиной: `actor health=1`, `car health=1`, без отскока и урона, PASS.

Autotest багажника: наведение на багажник сзади, слева и справа даёт `TryTrunk=true`; наведение на переднюю часть кузова и на боковую дверь — `false`.

Зум камеры теперь не меняет FOV: `kCAM_ZOOM_IN/OUT` и колесо вызывают `CCameraLook::Move`, который двигает камеру через `dist` в пределах `lim_zoom`.

Autotest `rs_car_god`: при включённой команде урон `-0.4` не изменил health (0.6), после выключения health уменьшился до 0.2; команда читается и сбрасывается корректно.

Autotest destruction: `CarExplode` для `veh_niva_green` с `veh_empty` в `[destroyed]` пишет `! [destroyed] visual has no physics shapes: dynamics\vehicles\veh_empty` и продолжает работу без `[error]`, PASS.

Autotest спавна BRDM: загрузка сейва с `veh_niva_green` и `g_spawn veh_brdm_nogun` (один и несколько раз подряд) не даёт `anim kils bone matrix` и `[error]`. До фикса на `left_caliper`/`right_caliper` воспроизводился тот же assert с субнормальными элементами матрицы.

Autotest выхода из машины: сейв с актёром в `veh_niva_green`, `kCAM_2` + `kUSE`, дверь открывается, через 400 мс `detach_Vehicle` выполняется в `UpdateCL`, `holder` после выхода `nil`, `errors=0`, PASS.

Autotest эффектов повреждения: `SetfHealth(0.25)` запускает `Play1`/`Play2`, затем `SetfHealth(0.60)` останавливает только `Play2`, `SetfHealth(1.0)` — только `Play1`; повторных запусков/остановок нет, `errors=0`, PASS.

Звук машины: отложенная остановка в микшере теперь делает фейд ~100 мс, а loop `snd_engine` не останавливается на холостом ходу и остаётся на нулевой громкости. Debug/Release/RelWithDebInfo пересобраны, autotest без `[error]`.

`axle_friction` в воздухе: Debug собран, общий autotest `RESULT: PASS`, `errors=0`. Отдельный сценарий с подвешенным колесом требует ручной проверки: в автоматическом прогоне машина не создаётся и двигатель не запускается.

### Этап 1: безопасность вычислений и жизненный цикл

- `EngineCurTorque`, `DriveWheelsMeanAngleRate`, `RefWheelMaxSpeed` и разностный множитель защищены от деления на ноль и пустых списков колёс/передач.
- `Gauge_struct` и `Suspension_struct` теперь принадлежат `CCar` через `xr_unique_ptr`; `net_Destroy` сбрасывает callbacks, очищает параметры, турели и все контейнеры, включая `m_doors_recurs`.
- `thread_spawn` для drag-callback больше не передаёт сырой `this`: используется ID машины и повторный поиск объекта после задержки.
- Удалены мёртвые `b_transmission_switching` и `model_cache`; `fixed_step * 100.f` вынесен в `FixedStepCompensation`; `m_last_cotact_time` переименован в `m_last_contact_time`.

Autotest stage 1: общий прогон и спавн `veh_zaz968` через `-autotest_post_cmd` — `RESULT: PASS`, `errors=0`.

### Этап 2: структурный рефакторинг

- `cb_Gauge` разбит на диспетчер и отдельный `Update*Gauge`-метод для каждого прибора.
- `SpawnInitPhysics` разбит на `CreateCharacterScraper`, `CreateCarTurrets`, `ApplyBonePhysicsParams` и `BindGaugeAndSuspensionCallbacks`; три scraper-сферы создаются циклом по z-смещениям.
- `ParseDefinitions` разбит на загрузчики driver/camera, handling/camera, engine, sound, transmission и visual definitions.
- `PhDataUpdate` разбит на упорядоченные этапы: objects, engine/brakes, doors, transmission, slip, wheelie, drift, engine shake, steering, wheel physics, traction/suspension. Порядок вызовов сохранён.

Проверки stage 2: Debug/Release/RelWithDebInfo собраны; общий autotest и спавн `veh_zaz968` — `RESULT: PASS`, `errors=0`.

### Этап 3: гигиена кода

- Из `Car.cpp` удалены блоки `// UNUSED`, закомментированный код и комментарии в битой кодировке; из `CarWheels.cpp` удалены закомментированные `Msg`-строки.
- В `Car.cpp` убраны дублирующий include `xr_input.h` и mid-file include `EnnumerateVertices.h`; include перенесён в начальный блок.
- Ручные iterator-циклы по `m_wheels_map`, `m_doors`, `m_driving_wheels`, `m_steering_wheels`, `m_breaking_wheels`, `m_exhausts`, `m_car_weapons`, `bone_map` и `LL_Bones()` заменены на range-for.
- Циклы с `erase` (`m_doors_update`), `find` (`is_Door`, `Get_Door` и т.п.) и параллельные итераторы `RestoreNetState` оставлены без изменений.

Проверки stage 3: Debug/Release/RelWithDebInfo собраны; общий autotest и спавн `veh_zaz968` — `RESULT: PASS`, `errors=0`.

### Этап 4: разбиение оставшихся крупных функций

- `BindGaugeAndSuspensionCallbacks` стал диспетчером; добавлены `BindGaugeCallback`, отдельные `Bind*Gauge`-методы для каждого прибора и `BindSuspension`. Порядок привязки и `pribor_arrows` сохранены.
- `UpdateWheelPhysics` разбит на `UpdateWheelSuspension`, `UpdateWheelDownforce`, `UpdateWheelTireSound`, `UpdateWheelTraction`, `UpdateWheelTractionTimeout`, `UpdateWheelAirborneFriction`; rain-фактор считается один раз через `CalculateRainFrictionFactor`.
- Удалены оставшиеся обрывки закомментированного кода в wheel-физике.

Проверки stage 4: Debug/Release/RelWithDebInfo собраны; общий autotest и спавн `veh_zaz968` — `RESULT: PASS`, `errors=0`.

### Этап 5: исправления поведения

- Зарегистрирована консольная команда `rs_car_unlimitedfuel` (флаг уже проверялся в `UpdateFuel`).
- `interior_volume` теперь применяется глобально к 3D-звукам в новом микшере через `psSoundCarFactor`; в первом лице фактор выставляется в `CCar::OnCameraChange`, сбрасывается при выходе из машины и её удалении. Погодные 2D-звуки (`ambient\rain` и капли по крыше) масштабируются в `CEffect_Rain::OnFrame`, дождь по шлему — в `CActor::PlayRainOnHelmetSound`. Для коробки передач, whine и звуков дверей добавлен флаг `sm_NoCarFactor`, поэтому они не глушатся вместе с остальными звуками.
- `UpdateWheelAirborneFriction` больше не вызывает `Neutral()` для ведущих колёс при нажатом газе (`e_state_drive == drive`, двигатель и сцепление включены), поэтому колёса раскручиваются в воздухе. При отпускании газа колесо снова нейтрализуется.
- `rs_car_info` показывает массу машины.
- `doors_use_recursive` открывает двери строго по порядку: следующая дверь запускается только после полного открытия предыдущей, а прямой обход через багажник заблокирован до наступления его очереди (`TryTrunk`). Повторное использование переключает цепочку на закрытие в обратном порядке. Добавлены `AreRecursiveDoorsOpened()` / `AreRecursiveDoorsClosed()` и защита итераторов `m_doors_recurs`.

Проверки stage 5: Debug/Release/RelWithDebInfo собраны; общий autotest, спавн `veh_zaz968` и прогон с `rs_car_unlimitedfuel 1` + `rs_car_info 1` — `RESULT: PASS`, `errors=0`.

### Этап 6: отображение громкости и окклюзия машины

- `rs_car_info` показывает настроенный `interior_volume` и текущий активный `psSoundCarFactor`.
- Звуки машины (`SCarSound`, двери) создаются с флагом `sm_NoOCC`. Микшер для таких слотов не считает окклюзию от кустов и препятствий: пропускаются `get_occlusion_to()` при рендере, плавное обновление `Volume.z` и пересчёт окклюзии при обновлении позиции. Радиус слышимости при этом по-прежнему учитывается.
- Это исключает просадку громкости двигателя, дверей, сигнала и остальных звуков машины, когда камера или сама машина находится в кустах.

Проверки stage 6: Debug/Release/RelWithDebInfo собраны; общий autotest и прогон с `rs_car_unlimitedfuel 1` + `rs_car_info 1` (со спавном `veh_zaz968`) — `RESULT: PASS`, `errors=0`.

### Этап 7: громкость салона при открытых дверях

- Активный `psSoundCarFactor` теперь пересчитывается каждый кадр для машины с водителем (`CCar::UpdateInteriorSoundFactor`), поэтому он реагирует не только на смену камеры, но и на состояние дверей.
- Если активна первая камера и открыта хотя бы одна обычная дверь (`!non_enterable && !non_exitable`, состояние `state != closed`), фактор становится средним между `interior_volume` и `1.0`:
  ```cpp
  psSoundCarFactor = 0.5f * (interior_volume + 1.0f);
  ```
  Это включает состояния `opening`, `opened` и `closing`; полностью закрытая дверь возвращает обычный `interior_volume`.
- Двери с `non_enterable` или `non_exitable` в расчёте не участвуют.
- `rs_car_info` дополнительно показывает `Open cabin door: yes/no`, чтобы видеть причину изменения `Active car volume`.

Проверки stage 7: Debug/Release/RelWithDebInfo собраны; общий autotest и прогон с `rs_car_unlimitedfuel 1` + `rs_car_info 1` (со спавном `veh_zaz968`) — `RESULT: PASS`, `errors=0`.

### Этап 8: физическая турель и сон машины

- Причина прыжков `veh_brdm` — физическая турель: её моторы постоянно удерживали цель и создавали реактивный момент на корпусе, а `CPHElement::Enable()` не давал элементам турели уснуть. Из-за этого корпус не проходил в auto-disable и дрожал на месте.
- В `CCarTurret` добавлены `WakePhysics()` и `ParkPhysics()`:
  - если турель неактивна и машина стоит (`< 0.15 м/с` и `< 0.15 рад/с`) дольше `0.75 с`, моторы турели обнуляются, скорости тел сбрасываются, а тела `machine_gun`/`machine_gun_tower` переводятся в disabled;
  - при движении машины (`> 0.25 м/с` или `> 0.25 рад/с`), активации турели, движении мыши или `SetParam()` тела снова включаются;
  - если оболочка включается целиком (посадка в машину, восстановление save), неактивная турель остаётся припаркованной до начала движения или активации.
- После парковки корпус машины получает возможность полностью уйти в auto-disable: в проверке `veh_brdm` скорость и угловая скорость становятся нулевыми, корневой элемент переходит в disabled вместе с турелью.

Проверки stage 8: Debug/Release/RelWithDebInfo собраны; общий autotest и отдельный спавн `veh_brdm` — `RESULT: PASS`, `errors=0`.

### Этап 9: оружие физической турели после парковки

- Нашлась вторая причина отсутствия стрельбы и типа патронов у `veh_brdm`: слот `wpn_section = btr60_mgun` ссылается на секцию, которой нет в базовом `gamedata`. Старый цикл создания оружия удалял невалидный слот, делал `--i` у `u16` и из-за переполнения больше не доходил до валидного `wpn_section_1 = wpn_pkm`. В итоге у физической турели было `0` орудий: `m_cur_gun == nullptr`, HUD не получал тип патронов, `Action(eWpnFire)` ничего не запускал.
- `CCarTurret` теперь перебирает все слоты `wpn_section` / `wpn_section_N`, пропускает отсутствующие секции и сохраняет последующие валидные орудия. `m_guns_size` выставляется по фактическому числу созданных орудий. Для `veh_brdm` без `btr60_mgun` остаётся рабочий `wpn_pkm`; при наличии основной секции работают оба орудия.
- `wpn_section` / `wpn_section_N` принимают и список секций через запятую: `CCarWeapon` выбирает первую существующую, поэтому модель может перечислять основной ствол и запасные (`stationary_mgun, wpn_pkm`). Если ни одной секции нет, слот по-прежнему пропускается.
- `WakePhysics()` при выходе из парковки включает всю физическую оболочку машины, а не только тела турели, и обновляет список патронов текущего орудия. Это гарантирует, что после auto-disable корпус, fire bone и состояние боеприпасов согласованы.
- `eWpnFire`, `eWpnAutoFire` и выбор орудия `SetGunCircle()` теперь также запрашивают пробуждение физики.

Проверки stage 9: Debug/Release/RelWithDebInfo собраны; общий autotest, спавн `veh_brdm` и stage 3 со спавном `veh_zaz968` — `RESULT: PASS`, `errors=0`. Целевой прогон с посадкой в `veh_brdm`, парковкой турели, активацией и стрельбой: HUD получает тип патронов, `OnShot` уменьшает боезапас, после деактивации турель снова паркуется.

### Этап 10: запуск двигателя при повреждениях и без топлива

- `CCar::StartEngine()` теперь запускает попытку даже при нулевом топливе: проигрывается звук стартера, но двигатель не заводится.
- Если игрок находится в машине (`OwnerActor()`), успешность попытки случайная:
  - играет `damage_particles1` — шанс равен нормированному порогу здоровья начала этой стадии (`2/3`);
  - играет `damage_particles2` — шанс равен нормированному порогу здоровья начала этой стадии (`1/3`); при обеих стадиях приоритет у `damage_particles2`.
- Для запуска сторонним методом без игрока вероятность не применяется: при наличии топлива двигатель запускается как раньше.
- При неудачной попытке звук глушения запускается сразу после `engine_sound_start_dellay`, не дожидаясь окончания клипа стартера; сам звук стартера в этот момент останавливается через `stop_deffered(CarDeferredStopFade)`, как остальные звуки машины. `b_starting` сбрасывается в этот же момент.
- Пока идёт неудачная попытка, циклы работающего двигателя не включаются, топливо не расходуется и не уходит в минус.
- Для машин без звука остановки двигателя состояние звука теперь корректно завершается, а не остаётся в `sndStoping`.

Проверки stage 10: Debug/Release/RelWithDebInfo собраны; общий autotest, спавн `veh_brdm` и stage 3 — `RESULT: PASS`, `errors=0`. Целевой прогон запуска: при здоровье `0.5` шанс `0.667`, при `0.2` — `0.333`, без топлива двигатель не запускается, а звук глушения запускается после `engine_sound_start_dellay`.

### Этап 11: индикаторы HUD и firsteye_panel

- В `CCar::VisualUpdate()` восстановлено обновление ламп `CUICarPanel`:
  - лампа двигателя показывает `b_engine_on`;
  - лампа света показывает `m_lights.IsOn()` (фары).
- При инициализации HUD обе лампы выставляются в выключенное состояние, поэтому пары `on/off` больше не рисуются одновременно.
- `CUICarPanel::ShowPanel()` теперь скрывает содержимое панели (`car_static`), а не вызывает `Show()` у всего окна. Благодаря этому `firsteye_panel = false` действительно убирает HUD в виде от первого лица; при других камерах он возвращается. `CCar::VisualUpdate()` уже вызывал `ShowPanel()` и `Show(true)` в правильном порядке.
- Для `firsteye_panel` используется существующая настройка машины (`veh_brdm` — `false`); в коде она читается в `CCar::Load`.

Проверки stage 11: Debug/Release/RelWithDebInfo собраны; общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 12: восстановление damage_particles после загрузки

- При загрузке `CDamagableItem::RestoreEffect()` больше не применяет заново уже активные стадии урона. Раньше он проходил с `1` до текущего уровня и при уровне `2` вызывал `Stop2()` и `Play2()` в одном кадре. Остановка партиклов срабатывала позже, из-за чего после загрузки оставался только `damage_particles1`.
- Теперь восстанавливаются только недостающие стадии начиная с `m_level_applied + 1`; уже работающий `damage_particles2` не перезапускается.

Проверки stage 12: Debug/Release/RelWithDebInfo собраны; общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 13: визуальная ось зависимой подвески

- В `CCar::cb_Suspension()` для зависимой подвески (`first_wheel` + `second_wheel`) раньше перезаписывалась только ось `i` матрицы кости. Оси `j`/`k` оставались прежними, из-за чего матрица переставала быть ортонормированной: скиннинг воспринимал это как сдвиг/масштаб, и визуальная ось «растягивалась».
- Теперь строится согласованный ортонормированный базис:
  - `i` направляется по линии между колёсами;
  - `j` берётся из исходной оси вверх и ортогонализуется к `i`;
  - `k` вычисляется как `i × j`.
  Длины исходных осей `i`/`j`/`k` сохраняются.
- Смещение `c.y` по-прежнему равно средней высоте колёс плюс `suspension_offset`; независимая подвеска не менялась.

Проверки stage 13: Debug собран; общий autotest — `RESULT: PASS`, спавн `veh_brdm` проходит без ошибок, связанных с подвеской.

### Этап 14: освобождение машины после выхода из Mincer

- `CBaseGraviZone::feel_touch_delete()` теперь освобождает объект, который удерживается телекинезом, перед удалением его из `m_ObjectInfoMap`. Раньше зона только убирала запись об объекте, а `CTelekinesis` продолжал держать машину: гравитация оставалась выключенной, и машина висела в воздухе после выхода из аномалии.
- Для освобождения вызывается `telekinesis()->deactivate(GO)`, а партиклы зоны останавливаются через `StopTeleParticles(GO)`.
- `CTelekinesis::clear_deactivate()` дополнительно восстанавливает гравитацию удерживаемым объектам. Этот путь используется, когда выброс Mincer заканчивается и объекты перестают удерживаться без импульса; без явного `set_ApplyByGravity(true)` они оставались висеть в воздухе.
- Проверено временным autotest-сценарием с `zone_mine_gravitational_strong` и `veh_zaz968`: после переноса зоны в сторону машина падает, после отключения зоны во время удержания — тоже. Общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 15: корректная позиция трупа при смерти в машине

- При смерти актёра `CEntity::KillEntity()` отцепляет его от машины через `use_HolderEx(nullptr, true)` → `CCar::detach_Actor()` → `CActor::detach_Vehicle()`. Позиция выхода бралась из `m_exit_position`, которая заполняется только при обычном выходе. Если игрок вошёл в машину и сразу погиб, там оставался `(0,0,0)`, и труп появлялся в начале координат; после предыдущего выхода могла использоваться старая точка на другом конце карты.
- Добавлен `CCar::RecalculateExitPosition()`: перед отцеплением точка пересчитывается от текущего положения машины по выбранной двери (или первой двери), а при отсутствии дверей/костей — по позиции машины.
- `CCar::detach_Actor()` вызывает пересчёт до отсоединения, поэтому `CActor::detach_Vehicle()` получает актуальную точку и создаёт персонажа/рагдолл рядом с машиной.
- Проверено временным autotest-сценарием: спавн `veh_zaz968`, посадка актёра и `kill`. До исправления позиция перед смертью была `(0,00 0,00 0,00)`, после — рядом с машиной (примерно `(264,33 19,66 551,96)` при машине в `(264,24 19,33 550,82)`). Общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 16: разбор ODE `LCP internal error` при спавне машины

- Сообщение воспроизводилось нестабильно: временный autotest спавнил `veh_zaz968` и примерно в части запусков получал один `LCP internal error, s <= 0`.
- В ODE добавлена диагностика решателя. В момент ошибки: `n=33, i=24, nub=20, cmd=5, si=21, si_lo=-3.0, si_hi=3.0, si_x=-3.0, si_w=0, si_dw=1.75e-4`, остров `veh_zaz968...`. Это не лимит колёсного шарнира и не нулевая масса: блокирующая строка — **friction-строка контакта** с пределом `±mu` (`mu=3`), уже стоящая точно на нижней границе.
- `dSolveLCP()` считал нулевой шаг `s == 0` внутренней ошибкой, прерывал решение и обнулял оставшиеся строки. Теперь нулевой шаг при уже активной границе применяет переключение состояния и продолжает решение; на один ведущий индекс допускается не более 8 таких переключений, после чего используется прежний аварийный выход.
- Дополнительно:
  - `CCar::SWheel::applywheelCollisionParams()` проецирует `fdir1` на плоскость контакта и нормализует его. ODE требует единичный касательный вектор; на уклонах оси машины не касательны, из-за чего friction-строки вырождались.
  - `characters_scraper_shell` получает `XFORM()` машины до `Activate()`, а не активируется в начале координат.
- Проверки stage 16: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`; 10 повторных запусков спавна `veh_zaz968` — ни одного `LCP internal error`.

### Этап 17: проверка высоты потолка при вставании в машине

- В LA `CPHMovementControl::ActivateBoxDynamic()` перед сменой стойки проверяет свободное место над головой. Этот код не был перенесён: в текущей ветке проверка сразу переходила к динамической активации бокса.
- Добавлена проверка для боксов `id == 0` и `id == 1`:
  - вокруг целевого бокса строится фрустум и через `g_SpatialSpacePhysic->q_frustum()` ищутся ближайшие физические объекты (кроме персонажа актёра);
  - если такие объекты есть, вверх из центра бокса пускается луч `GetPickResult()` с длиной радиуса бокса;
  - при попадании ближе радиуса вставание отменяется, и актёр остаётся в приседе.
- Это не даёт встать внутри кузова RAF/PAZ и толкнуть крышу/перевернуть машину.
- Проверено временным autotest-сценарием: спавн `veh_raf` над актёром; после запроса приседа и затем вставания состояние `mcCrouch` осталось `true`. В том же сценарии без машины в открытом месте после запроса вставания `mcCrouch` стало `false`.
- Проверки stage 17: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 18: сцепление и flotation по поверхностям для всей машины

- В `vehicles.ltx` добавлена секция `surface_params`, ссылка на неё задаётся в `m_car_base`; конкретная машина может переопределить секцию.
- Формат строки: `материал = friction, flotation`. `friction` — абсолютное базовое трение до множителей колеса; `flotation` — `0..1`, где `1` — без дополнительного сопротивления, `0` — максимальное; `-1` — оставить значение из `gamemtl.xr`.
- `CCar::LoadSurfaceParams()` резолвит имена материалов через `GMLib.GetMaterialIt()` и кэширует параметры по `SGameMtl::ID`. Неизвестные имена логируются и пропускаются.
- Колёса: `applywheelCollisionParams()` применяет `friction` до `mu_factor`, дождя, нитро и slip-множителей, а для `flotation` ставит override на тело колеса.
- Кузов/крыша: `CarBodySurfaceCallback` на основном шелле применяет те же значения к контактам со статической геометрией уровня. Колёса пропускаются, чтобы не перетереть их множители.
- В `CPHContactBodyEffector` добавлен flotation override. `CPHContact::SetFlotation()` создаёт или обновляет effector даже для материалов без `flSlowDown` (например, песок), поэтому торможение работает и для колёс, и для кузова/крыши, и в воде.
- В wheel info добавлены `surface_material`, `surface_friction` и `surface_flotation`; в общем info показывается последняя поверхность под кузовом.
- Конфиг: `ixr_addons/carpack/configs/misc/vehicles.ltx`, секция `[car_surface_params_default]`. Начальные значения: песок `0.55/0.88`, земля `0.85/0.95`, вода `-1/0.80`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Временный лог подтвердил для `materials\earth`: `surface_friction=0.85`, `surface_flotation=0.95`, flotation override применён (`recip=0.05`).

### Этап 19: общие параметры колёс и направление `bind_position_add`

- В `[wheels_params]` теперь можно задавать значения по умолчанию сразу для всех колёс: `radius_factor`, `velocity_factor`, `torque_factor`, `bind_position_add`, `bind_direction_add`. Секции конкретных колёс переопределяют эти значения.
- `radius_factor` теперь применяется в `SWheel::Init()` после `e->getRadius()`. Раньше он умножал неинициализированное поле `radius` в `SWheel::Load()`, а затем результат перезаписывался, поэтому параметр фактически не работал.
- `bind_position_add` теперь трактуется в модельном пространстве и переводится в пространство родительской кости через обратную bind-ориентацию. Это исправляет рулящие колёса: их родитель (`left_caliper`/`right_caliper`) повёрнут, и старое сложение напрямую в `bind_transform.c` смещало колесо не в ту сторону. Временный лог: для задних колёс offset `(0, 0.1, 0)` остался `(0, 0.1, 0)`, для передних с учётом родителя получился `(0, 0, -0.1)`.
- Гироскопический режим и множитель инерции колёс проверены и удалены: на руление они не влияют. Параметр `gyroscopic_mode` из конфигов машин удалён.
- Из wheel info убраны `material_pair_friction` и `material_flotation`; остались `surface_material`, `surface_friction`, `surface_flotation`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Временный конфиг с defaults в `[wheels_params]` подтвердил `radius_factor = 1.2` (`0.303 → 0.363`), `velocity_factor = 1.1`, `torque_factor = 1.2` и применение `bind_position_add` ко всем колёсам.

### Этап 20: взаимодействие с дверью через дочернюю кость

- Добавлен `CCar::GetDoorBone()`: от кости, на которую смотрит игрок, он поднимается по `CBoneData::GetParentID()` до первой кости, зарегистрированной в `m_doors`.
- `Get_Door()`, обе перегрузки `is_Door()`, `GetNearestDoor()` и `TryTrunk()` теперь используют этот резолвер. Поэтому стекло, ручка или другая дочерняя кость двери открывает/закрывает саму дверь.
- Проверка багажника дополнительно требует `m_bone_trunk != BI_NONE`, чтобы отсутствие багажника не совпадало с `BI_NONE` при промахе.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Временный лог подтвердил корректный обход иерархии дверей; в использованных тестовых моделях стекло не было отдельной дочерней костью, поэтому наведение на стекло нужно проверить в игре.

### Этап 21: подсказка двери только при наведении на дверь

- Раньше `CActor::UpdateCL()` выставлял `car_character_use` («Открыть дверь») при любом взгляде на машину в пределах `PICKUP_DISTANCE`, даже если под прицелом был только кузов.
- Добавлен `CCar::IsDoorInSight()`: через `GetNearestBone()` и `GetDoorBone()` проверяет, что под прицелом дверь или её дочерняя кость, и что дверь находится в пределах `use_distance`.
- В `Actor.cpp` подсказка `car_character_use` теперь выставляется только при `IsDoorInSight()`. Багажник и `usable_bones` обрабатываются как раньше; для не-машин поведение не менялось.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 22: выход через открытую дверь с прозрачной верхней вставкой

- `CCar::SDoor::CanExit()` для открытой, открывающейся или сломанной двери разрешает выход только если луч проходит через `TestPass()` или через область, где дверь находилась в закрытом положении. Область кэшируется в `SDoor::ExitArea` методом `BuildExitArea()`: он собирает вершины визуальной геометрии двери и её дочерних костей через `IKinematics::EnumBoneVertices()` и строит AABB в bind-пространстве двери. Поэтому прозрачная верхняя вставка входит в проём, даже если у неё нет отдельной physics-кости/OBB, а выйти, глядя в любое место машины, по-прежнему нельзя.
- `BuildExitArea()` вызывается в `SpawnInitPhysics()` после `CalculateBones()`. Кэш хранится в bind-пространстве двери и при проверке трансформируется через `XFORM() * bones_bind_forms[bone_id]`, поэтому после загрузки сохранения с уже открытой дверью проём остаётся на месте закрытой двери. Если `EnumBoneVertices()` не вернул вершины, используется прежний fallback по closed-bind OBB.
- Логика `Use()` не менялась: нажатие на саму дверь по-прежнему переключает/закрывает её. Выход срабатывает, когда прицел не попадает в дверь, а проходит через свободное пространство открытого проёма.
- `CCar::Exit()` теперь выбирает не первую подходящую дверь в порядке `m_doors`, а лучшую по направлению взгляда: учитывается `TestPass()` и скалярное произведение направления на дверь с направлением камеры. Это не даёт выйти через ранее открытую левую дверь, когда игрок смотрит в правый или другой проём.
- `CCar::Exit()` записывает `m_exit_door_bone` выбранной двери. `detach_Actor()` вызывает `RecalculateExitPosition()`, и без этого поля она откатывалась к первой двери в `m_doors` — обычно задней, из-за чего игрок появлялся сзади машины вместо открытой двери.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 23: сопротивление воды для машин с высокой подвеской

- Контактная flotation в ODE применяется к телу, которое пересекает воду. Если кузов находится выше поверхности, а в воде только колёса, вода не замедляла машину.
- Добавлен `CCar::UpdateWaterDrag()`; вызывается из `PhDataUpdate()` на каждом физическом шаге. Для каждого колеса вертикальный луч по статической геометрии ищет первый liquid-треугольник, вычисляет долю погружения колеса и drag-фактор.
- Drag применяется к физической оболочке по той же формуле, что `CPHContactBodyEffector::Apply()`: `10000 * (1 - flotation)^2 * drag_factor`, с ограничением `mass / step`. Flotation берётся из `surface_params` машины (в `vehicles.ltx` для `materials\water` задано `0.10`), иначе из `fFlotationFactor` материала.
- Drag-фактор линейно зависит от погружения колеса: `0` — колесо только касается поверхности, `0.5` — погружено наполовину, `1.0` — полностью в воде. Сопротивление растёт плавно вместе с погружением.
- Если колёса касаются воды, `UpdateWaterDrag()` становится единственным источником сопротивления: контактная flotation кузова и колёс для liquid-материалов подавляется через `SetFlotation(..., 1.0)` (в `CarBodySurfaceCallback()` и `applywheelCollisionParams()`), поэтому у поверхности нет конфликта двух drag-источников и полного замедления из `vehicles.ltx` при касании. Когда колёса не в воде, контактная flotation кузова работает как раньше.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Временный тест на Jupiter: машина, поставленная в воду, определила уровень воды и погружение колёс при кузове выше поверхности; drag применялся.

### Этап 24: удержание spring_loaded дверей после загрузки

- В `CCar::SDoor::RestoreNetState()` для открытых, открывающихся и закрывающихся дверей теперь заново выставляются `open_time`, `real_open_time` и `real_close_time`.
- Раньше эти таймеры не сохранялись в сейве. После загрузки `Update()` мог сразу переключить `spring_loaded` дверь на слабый удерживающий момент или сработать по устаревшему `real_open_time`, из-за чего открытая дверь переставала удерживаться.
- `open_time` инициализирован в конструкторе `SDoor`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 25: ремонт и заправка из инвентаря машины

- В окне инвентаря машины (`mmDeadBodySearch`, партнёр — `CCar`) добавлены действия контекстного меню:
  - «Починить» — для предмета из `repair_item` в секции машины (`vehicles.ltx`);
  - «Заправить» — для предмета из `refuel_item`; объём одной заправки задаёт `refuel_amount`.
- В `[m_car_base]` (`vehicles.ltx`) заданы тестовые значения: `repair_item = medkit_scientic`, `refuel_item = vodka`, `refuel_amount = 10`. Их можно переопределять в секциях конкретных машин.
- Если `repair_item`/`refuel_item` не заданы, соответствующие действия недоступны. `refuel_amount` задаёт литров на один предмет; при отсутствии используется 10 л, а `refuel_amount = 0` отключает заправку.
- Действия доступны только пока актёр находится в машине: в инвентаре машины партнёр должен совпадать с текущей машиной, в инвентаре игрока используется машина из `Actor()->Holder()`. Снаружи, в том числе при открытом багажнике, действия скрыты.
- Ремонт и заправка блокируются, когда скорость машины выше 1 км/ч.
- Машина для действий определяется через `Actor()->Holder()`, а не через `GetPartner()`; это устраняет вылет при использовании предметов рядом с машиной при устаревшем или уже удалённом партнёре.
- Прицел в машине скрыт, пока не активна турель с оружием (`CCar::HasWeaponActive()`).
- `last_contact_time` — абсолютное время `Device.dwTimeGlobal` последнего контакта колеса с землёй, а не таймер; в `car_info` не выводится.
- Предмет не нужно перекладывать в багажник: действие доступно из инвентаря игрока, даже если багажник заполнен. Предметы в багажнике машины также поддерживаются.
- Ремонт: здоровье кузова восстанавливается на `repair_amount` от максимума (значение из секции машины в `vehicles.ltx`), а двери и колёса при любом использовании ремонтного предмета восстанавливаются полностью. Если кузов уже цел, но есть повреждённые двери/колёса, ремонт всё равно доступен.
- Заправка: один предмет из `refuel_item` добавляет `refuel_amount` литров. При полном баке действие скрыто и предмет не расходуется.
- Расход предмета в SP выполняется через удаление объекта и обновление UI; для MP действия пока скрыты, в коде оставлены точки для серверного события.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 26: коллизия с трупами и characters scraper

- `characters_scraper_shell` создавался с `SetIgnoreDynamic()`. В ODE это выставляет `NCClassDynamic`, поэтому scraper не сталкивался с персонажами и ragdoll-трупами: их оболочки тоже относятся к dynamic class. В результате трупы не отталкивались, а основной кузов и колёса могли их придавливать.
- `SetIgnoreDynamic()` убран, `SetIgnoreStatic()` оставлен. `CollisionDetectionCallback` теперь отсекает контакты с самой машиной, другими машинами, актёром и предметами инвентаря, но пропускает живых NPC и трупы.
- Коллизия основного кузова и колёс с трупами не отключается: `SetIgnoreRagDoll()` не вызывается, требование сохранить коллизию выполнено.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: переехать труп и проверить, что машина не застревает, а труп отталкивается.

### Этап 27: синхронизация анимации водителя с рулём

- Раньше `steer_Vehicle()` вызывался напрямую из `CarInput` на каждое нажатие/отпускание клавиши. При одновременном нажатии двух клавиш направление анимации расходилось с фактическим состоянием руля. На геймпаде `OnGamepadAxisMove` дополнительно вызывал `PlayCycle` почти каждый кадр, перезапуская цикл.
- Добавлен `CCar::UpdateSteerAnimation()`, который вызывается из `CarInput` сразу после изменения руления и из `CCar::UpdateEx()`. Направление и idle берутся из итогового `e_state_steer`, поэтому анимация включается и выключается с прежней скоростью, а комбинация клавиш больше не рассинхронизирует её.
- Прямые вызовы `steer_Vehicle()` из обработчиков клавиш и оси геймпада заменены на общий вызов `UpdateSteerAnimation()`. `m_steer_anim_state` сбрасывается при посадке актёра.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен визуальный прогон от третьего лица: поворот, удержание и возврат руля.

### Этап 28: звук шин и отдельный контакт каждого колеса

- `UpdateWheelTireSound()` останавливал `tire_drive` только по глобальному `mb_traction`. Если одно колесо оставалось на земле, звук висящего в воздухе колеса продолжал играть.
- После включения `characters_scraper_shell` для коллизии с трупами scraper начал контактировать и с собственной машиной. Эти контакты попадали в `WheellCollisionCallback`, обновляли `traction`/`last_contact_time` и запускали звук шин. Теперь `WheellCollisionCallback` отбрасывает контакты со scraper по `CollisionDetectionCallback`.
- Теперь остановка проверяет контакт конкретного колеса (`last_contact_time`) и низкую скорость, а `tire_drive` не остаётся играть на месте. При потере контакта сбрасываются `buxe`/`breaking`/`slide`, чтобы занос не перезапускал звук после приземления. Минимальная частота звука поднята с `0` до `0.1`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: прыжок/отрыв колёс, приземление, разные поверхности.

### Этап 29: непрерывные брызги от колёс в воде

- Контакт колеса с поверхностью воды существует только при пересечении поверхности. Поэтому `SWheel::Play()` запускал частицы `hit_water` только при въезде в воду; когда колесо уже под поверхностью, новых контактных событий нет.
- `CCar::UpdateWaterDrag()` и так каждый физический шаг находит liquid-треугольник и вычисляет погружение каждого колеса. В него добавлен периодический вызов пары материалов `objects\car_wheel`/жидкость: позиция берётся на уровне воды под колесом, направление — по скорости колеса, размер — от скорости машины или окружной скорости колеса.
- Эффект создаётся не чаще одного раза в 100–150 мс на колесо, только при погружении выше 0.02, в радиусе 70 м от камеры и когда движется машина или вращается само колесо (это важно после полного погружения, когда сопротивление воды быстро гасит скорость кузова). Первая камера и настройки звука шин на это не влияют.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон на воде: въезд, движение, поворот и задний ход.

### Этап 30: камера третьего лица не уходит под воду

- В `CCar::cam_Update()` для `EctSecondCam`, `EctThridCam` и `EctFourthCam` добавлена проверка уровня воды. Она выполняется и для точки обзора до расчёта дистанции, и для итоговой позиции камеры.
- Вода ищется вертикальным лучом по статической геометрии: среди попаданий выбирается ближайший liquid-треугольник выше камеры. Луч начинается выше машины и заканчивается чуть ниже камеры, поэтому вода под мостом или берегом не поднимает камеру сквозь перекрытие.
- Если камера ниже поверхности воды, она поднимается на `0.3 м` над ней. Первая камера и свободная `EctFiveCam` не затрагиваются.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: въезд в воду, движение вдоль берега, камеры 2/3/4.

### Этап 31: компактный character scraper

- После включения коллизии scraper’а с ragdoll-трупами трупы начали отскакивать от машины на расстоянии нескольких метров. Причина — геометрия scraper’а: три сферы радиусом `0.5 * Radius()` со смещениями `±0.7 * Radius()` по длине выходили примерно на метр за пределы кузова.
- Затем выяснилось, что один OBB по визуальному bounding box тоже слишком велик: в него попадают части модели в bind-позе, выходящие за реальный кузов. Для ZAZ визуальный box был `2.89 × 2.26 × 4.06 м`, а объединение костных боксов кузова — около `1.62 × 1.55 × 3.98 м`.
- Scraper теперь состоит из набора OBB по костям `bone_map`: бокс каждой кости берётся через `LL_GetBox()`, переводится в пространство машины через `bones_bind_forms` и получает отступ `0.05 м`. Если у машины нет подходящих костных боксов, используется прежний визуальный AABB как fallback.
- `SetIgnoreStatic()`, динамические контакты с персонажами/ragdoll-трупами и отсечение самой машины, других машин, актёра и предметов сохранены.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: труп рядом с машиной, под машиной, проезд через труп.

### Этап 32: demo_record в машине

- `CCar::cam_Update()` всегда применял камеру машины напрямую через `OwnerActor()->Cameras()`, поэтому камера `demo_record` из `Level().Cameras()` не могла перехватить управление. Ввод при этом уже был захвачен записью, из-за чего управление казалось зависшим.
- Теперь при наличии `cefDemo` камера машины обновляется через `Level().Cameras().UpdateFromCamera()`, как это уже делает обычная камера актёра. То же добавлено для камеры активной турели `CCarTurret::cam_Update()`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: `demo_record` в машине, движение камеры мышью и клавишами, выход по ESC, обычная камера после записи.

### Этап 33: защита R4 при смене камеры в demo_record

- При переключении камеры от третьего лица в `demo_record` R4 падал в `CRender::apply_lmaterial()`: `RCache.get_ActiveTexture()` мог вернуть `nullptr`, после чего код читал `T->m_material`.
- В `apply_lmaterial()` добавлен fallback на нейтральный материал, если sampler остался без текстуры. Это не даёт смене камеры или неполному набору render state уронить весь рендер.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: demo_record и переключение камер 1/2/3/free.

### Этап 34: запрет укусов мутантов в машине

- В `vehicles.ltx` в `[m_car_base]` добавлен параметр `allow_mutant_bite_in_car = false`.
- В движке значение по умолчанию — `false`; если параметра нет или он выключен, мутанты не наносят укус игроку, находящемуся в машине.
- Фильтр добавлен в `CBaseMonster::HitEntity()`, `CBaseMonster::Hit_Wound()` и в контроллере; отдельная проверка добавлена для крыс, которые отправляют `GE_HIT` напрямую.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: крыса, собака и другой кусающий мутант при игроке в машине; при `allow_mutant_bite_in_car = true` урон должен вернуться.

### Этап 35: стабильное направление нелинейного руля после загрузки

- `SWheelSteer::Init` вычислял `pos_right` из мировой ориентации physics-элемента колеса (`element->mXFORM.i.y`). Если машина загружалась из сейва в перевёрнутом положении, компонента `i.y` меняла знак, `GetSteerAngle()` инвертировался, и `steer_nonlinear` начинал выворачивать колесо быстрее, а возвращать медленнее: ветка `back = 1.5` срабатывала не с той стороны, а `SteerIdle` возвращал колесо через ограничитель.
- Теперь `pos_right` берётся из bind-ориентации `bones_bind_forms[bone_id].i.y`, как уже сделано для `pos_fvd` в `SWheelDrive`. Знак не зависит от мирового поворота машины.
- Проверка: autotest со спавном `veh_zaz968` вверх колёсами (`o_Angle.x = pi`). До исправления `SteerLeft` уводил угол в `lo_limit`, после — в `hi_limit`, а `SteerIdle` плавно возвращает его к нулю. Загрузка сейвов, сделанных в машине с вывернутым влево и вправо рулём, восстанавливает угол с правильным знаком.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 36: стандартизация параметров дверей

- Общие множители дверей теперь: `open_torque_factor` (момент) и `open_vel_factor` (скорость). Оба читаются из секции `[doors]` модели и могут быть переопределены одноимённым ключом в user data модели в секции с именем кости двери.
- Удалены устаревшие per-direction параметры `torque_factor_opening`, `a_vel_factor_opening`, `torque_factor_closing`, `a_vel_factor_closing`. Открытие и закрытие больше не различаются по моменту и скорости: используется один `torque` и один `a_vel`.
- `a_vel` конкретной двери теперь вычисляется как `M_PI * open_vel_factor` в `SDoor::Init()`; `open_torque_factor` переведён с `r_u16` на `r_float`.
- В `veh_base.ltx` в `[veh_base_doors]` добавлен `open_vel_factor = 1`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 37: дождевое трение не действует на колесо в воде

- У `CCar::SWheel` появился флаг `InWater`: он выставляется, когда колесо касается жидкости или погружено в неё.
- Контакт с liquid-материалом сразу помечает колесо как `InWater`, а `CCar::UpdateWaterDrag()` каждый шаг уточняет флаг лучом вниз и глубиной погружения. Поэтому флаг работает и для полностью погружённого колеса, которое касается дна, а не поверхности воды.
- В `applywheelCollisionParams()` множитель `friction_rain_factor` больше не применяется к `sp.mu`, если колесо в воде. `friction_nitro_factor` продолжает применяться.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 38: сила возврата костей в нейтральное положение

- Добавлен per-bone параметр `return_force` (момент на радиан) в user data модели, в секцию с именем кости. Пример: `[kabina]` в `veh_kamaz_u_05.ltx`.
- `ApplyBonePhysicsParams()` собирает список таких костей, а `UpdateReturnBones()` каждый физический шаг читает углы шарнира и применяет момент `-angle * return_force` вокруг мировой оси. Один `return_force` используется для всех осей кости.
- Поддерживаются `hinge` и `full_control`: у `full_control` обрабатываются три AMotor-оси, у `hinge` — одна. `hinge2`, `slider` и `ball` пропускаются, так как не дают подходящего угла возврата.
- Добавлена мёртвая зона `0.001` рад, чтобы кость не будила физику на околонулевом шуме.
- В `veh_kamaz_u_05.ltx` в `[kabina]` добавлен пример `return_force = 10000`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest, stage 3 и спавн `veh_kamaz` — `RESULT: PASS`, `errors=0`.

### Этап 39: мутанты атакуют машину, а не игрока в ней

- Пока игрок в машине, `CMonsterEnemyManager::GetTrackingPosition()` и `get_enemy_position()` возвращают ближайшую точку на bounding box машины. Мутанты идут к корпусу, а не к скрытой позиции игрока внутри салона.
- `CMeleeChecker::distance_to_enemy()` для такого случая считает дистанцию до корпуса машины, поэтому ближняя атака начинается снаружи, до физического контакта.
- `CControlAnimationBase::check_hit()` использует точку на корпусе для проверки дистанции и FOV, а трассировка луча принимает попадание в объект машины.
- Удар ближнего боя перенаправляется в машину через `CActor::HitCar()` и `CCar::HitFrom()`, если `allow_mutant_bite_in_car = false` (по умолчанию). Если параметр включён, укус по игроку сохраняется. Перенаправление добавлено в `CBaseMonster::HitEntity()`, `Hit_Wound()`, атаку крыс, `CController::HitEntity()` и специальный удар псевдогиганта. Перенаправляются только физические типы удара (`wound`, `strike`, `physic_strike`); психический урон в машине не блокируется.
- Психическая атака контроллера проходит через корпус машины: `Hit_Psy` больше не возвращается сразу, если игрок за рулём. Это касается прямого удара `control_hit()` (30 ед.) и урона трубы `m_tube_damage` в `death_glide_end()`.
- Столкновение мутанта с машиной, за рулём которой сидит игрок, больше не наносит мутанту урон, если машина движется медленнее 5 км/ч. Быстрая машина по-прежнему может задавить мутанта.
- Проверка: autotest со спавном `veh_zaz968` и `m_dog_e` рядом с игроком в машине — собака атаковала машину (`power=0.15`), контакта с корпусом не было, `RESULT: PASS`, `errors=0`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 40: пси-атака контроллера в машине

- `CBaseMonster::Hit_Psy()` больше не блокируется при `IsInCar()`. Пси-урон контроллера проходит через машину и попадает в актёра, как и на открытом воздухе.
- `CBaseMonster::HitEntity()` и `CController::HitEntity()` перенаправляют в машину только физические удары (`eHitTypeWound`, `eHitTypeStrike`, `eHitTypePhysicStrike`). Остальные типы, включая `eHitTypeTelepatic`, идут в актёра.
- Камера «присасывания» `CControllerPsyHitCamEffector` теперь стартует из `CActor::Cameras().Position()`, а не из `cam_Active()->vPosition`. В машине `CActor::cam_Update()` выходит раньше, а `CCar::cam_Update()` обновляет камеру машины через `OwnerActor()->Cameras().UpdateFromCamera()`; поэтому `cam_Active()` содержит устаревшую позицию до посадки. Исправлено и в одиночной игре (`death_glide_start`), и в MP (`GE_CONTROLLER_PSY_FIRE`).
- Импульс от пси-удара не применяется, пока игрок в машине: физический персонаж актёра уничтожается при `attach_Vehicle`, и импульс только накапливался бы в `vExternalImpulse` до выхода из машины.
- Проверка: autotest со спавном `veh_zaz968` и `m_controller_e` рядом с игроком в машине — контроллер применил трубу (`tube_damage = 0.25`), `Hit_Psy` сработал при `in_car=1`, `cam_mgr` отличался от устаревшего `cam_active`, `RESULT: PASS`, `errors=0`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 41: scraper больше не наносит машине урон о собственный корпус

- `CPhysicsShell* characters_scraper_shell` — отдельная оболочка, которая следует за машиной и выталкивает персонажей и ragdoll'ы. Она не была зарегистрирована в collision-группе основного shell машины, поэтому ODE создавала контакты между scraper и корпусом. `DamageReceiverCollisionCallback` получал такие контакты с `source_id = INVALID_OBJECT_ID`, а `CPHCollisionDamageReceiver::CollisionHit` превращал их в `eHitTypeStrike`.
- На скорости контактная энергия превышала `collision_hit_threshold` (у `veh_zaz968` — `0.20`), и машина получала повторный strike-урон каждый физический шаг: здоровье падало с `1.0` до `0.3` примерно за секунду, затем срабатывал `CDelayedActionFuse` и машина взрывалась.
- В `CCar::net_Spawn()` после `CPHSkeleton::Spawn(e)` scraper регистрируется в той же `CLGroup`, что и `m_pPhysicsShell`. Если у основного shell группы нет (модель без `[collide] not_collide_parts`), группа создаётся через `RegisterGroup()` и в неё регистрируются обе оболочки. Персонажи и ragdoll'ы не являются group-объектами, поэтому scraper продолжает их выталкивать.
- Проверка: autotest с разгоном `veh_zaz968` до ~50 км/ч. До исправления — 120 `CollisionHit` с `src=INVALID` и падение здоровья с `1.0` до `0.3`; после исправления — 0 попаданий и здоровье `1.0` на всём разгоне.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 42: сохранение состояния двигателя и фар

- Состояние двигателя (`b_engine_on`) и головных фар (`m_lights.IsOn()`) сохраняется в клиентских данных машины.
- Legacy-путь `CCar::save()`/`CCar::load()`: после `inherited::save()` пишется маркер `CarRuntimeStateMagic` (`0x43415253`, "CARS"), затем два байта состояния и только потом топливо. При загрузке маркер проверяется; если его нет (старый сейв), чтение перематывается назад и топливо читается в старом формате. Благодаря префиксу маркер не пересекается с данными script binder, которые идут после блока `CCar::save()`.
- Новый путь `CCar::Serialize()`: состояние лежит в отдельном вложенном чанке `CCar::runtime_state`; в старых сейвах этого чанка нет, поэтому они загружаются без ошибок.
- При загрузке флаги сначала складываются в `m_saved_engine_on`, `m_saved_lights_on`, `m_has_saved_runtime_state`, а применяются в конце `CCar::net_Spawn()`, когда уже созданы физический shell, звуки и источники света.
- Включённый двигатель восстанавливается без повторного проигрывания стартера: `b_engine_on = true`, `b_starting = false`, `m_current_rpm = m_min_rpm`, `m_current_engine_power = 0`, `m_car_sound->Drive()`.
- Головные фары включаются/выключаются через `CCarLights::SwitchHeadLights()` только при отличии сохранённого состояния от текущего.
- Проверка: autotest с сохранением и загрузкой `veh_zaz968` при включённых двигателе и фарах — в логе `save engine=1 lights=1`, после загрузки `load engine=1 lights=1`, `restore request engine=1 lights=1`, `restored engine=1 lights=1`. Контрольный прогон без включения двигателя/фар даёт те же самые Debug-ассерты `CPHElement::Deactivate` при выгрузке уровня, то есть они не связаны с новым состоянием.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 43: крах при поломке двери без физического joint

- Воспроизведение: `veh_brdm` в режиме полёта врезался в стену; `DoorHit()` → `CDamagableHealthItem::Hit()` → `SDoor::Break()` → `SDoor::ClosedToOpening()` падал на `joint->PSecond_element()->SetAirResistance(...)`, потому что `joint` был `nullptr`.
- Причина: `SDoor::Init()` возвращается раньше, если для кости двери нет физического hinge. Такая дверь остаётся в `m_doors` и может получить урон; `Break()` вызывает `ClosedToOpening()`, а там проверки `joint` не было.
- В `SDoor::ClosedToOpening()` добавлена проверка `joint` и `joint->PSecond_element()`: дверь без физического hinge всё равно помечается сломанной, но физическая часть открытия пропускается.
- В `SDoor::Init()` joint без второго элемента теперь считается непригодным: `joint` сбрасывается в `nullptr`, чтобы последующие проверки `if (!joint)` корректно отсекали такую дверь.
- Заодно убран случайный символ `w` в начале строки `SetAirResistance` в рабочей копии (он ломал сборку).
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 44: `[damage_items] = 0` — явная неуязвимость

- Значение в `[damage_items]` передаётся в `CDamagableHealthItem::Init(value, 1)` и является **максимальным здоровьем** части, а не коэффициентом иммунитета. `0` означает нулевое здоровье, а не «бесконечное».
- В старом коде `CDamagableItem::DamageLevel()` считал `Health() / m_max_health`; при `m_max_health = 0` получалось `0/0` (NaN). Преобразование NaN в `u16` — неопределённое поведение: в одной сборке получался уровень 0 (деталь не ломалась), в другой — уровень 1, и дверь ломалась с первого удара.
- Теперь `m_max_health <= 0` обрабатывается явно: `CDamagableHealthItem::Hit()` сразу возвращается, а `CDamagableItem::DamageLevel()` возвращает 0. Это приводит конфиги `[damage_items]` в соответствие с их смыслом: `0` = деталь неуязвима.
- Это касается в первую очередь `left_door`/`right_door` у `veh_brdm` и дверей/колёс других машин, где в `[damage_items]` стоит `0`. Двери без физического сустава с положительным здоровьем (например, `back_bamper` по умолчанию) по-прежнему защищены проверкой в `SDoor::ClosedToOpening()`.
- Проверка: прямой `hit` по `left_door` `veh_brdm` (`power = 10`, `strike`) — дверь не ломается; в логе до исправления `DamageLevel` давал `ratio=-nan(ind)`, после — деталь пропускает урон.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 45: двери без физического сустава неуязвимы

- `CCar::DoorHit()` больше не вызывает `SDoor::Hit()` для двери с `joint == nullptr`. Такая дверь не может открыться или визуально сломаться, поэтому урон ей бессмысленен и лишь раньше приводил к `SDoor::Break()` и падению на null joint.
- `SDoor::ApplyDamage()` также игнорирует уровни урона при `joint == nullptr` — это закрывает путь через `CDamagableItem::HitEffect()` для старых сейвов и любых косвенных вызовов.
- `SDoor::RestoreNetState()` для двери без сустава принудительно ставит `state = closed`: старое сохранение с записанным `broken`/`opened` не оставит такую дверь в некорректном состоянии.
- Теперь `[damage_items]` для дверей без сустава фактически не важен: они не ломаются независимо от значения. Для дверей с суставом настройка работает как раньше.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 46: возврат кабины и устойчивость `return_force`

- Причина краха Kamaz в Debug: `CPHJoint::GetAxisAngleRate()` для `full_control` вызывает ODE `dJointGetAMotorAngleRate()`, которая не реализована и завершает процесс (`0xC0000409`). Теперь скорость угла для `hinge`/`full_control` считается конечной разностью нормализованного угла за физический шаг, без ODE rate API.
- Причина «кабина не возвращается»: знак момента был перевёрнут относительно соглашения ODE. Углы `dJointGetHingeAngle()` и AMotor Euler измеряются противоположно повороту второго элемента, поэтому `-angle * return_force` работал как антипружина: уводил кабину от bind-позы, а при `return_force = 1000000` раскачивал всю машину.
- `UpdateReturnBones(step)` теперь применяет `+angle * return_force + rate * return_damping` вдоль каждой оси, суммирует моменты по элементу и каждый шаг пишет момент (включая нулевой), чтобы не оставлять старый момент в ODE.
- `return_damping` можно задать в секции кости; по умолчанию берётся `2 * sqrt(return_force * 56)` — критическое демпфирование для типичной кабины. Это предотвращает численную раскачку при больших `return_force`.
- Проверка: `veh_kamaz`, `[kabina] return_force = 1000000`; после импульса `apply_force(0, 0, 500000)` угол кабины отклонялся до ~0.036 рад и возвращался к ~0.0056 рад менее чем за секунду. Угловая скорость машины не превышала ~0.09 рад/с, вращения не было, краха нет. Остаточные ~0.0056 рад — равновесие пружины с весом кабины.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 47: звук двигателя и выхлоп после загрузки

- Причина: `RestoreEngineAndLights()` вызывается в конце `net_Spawn()`, когда при загрузке уровня звуковая и партикловая подсистемы ещё могут быть приостановлены. Вызовы `play()`/`Play()` молча отбрасывались, а `UpdateDrive()` для `snd_idle` только регулировал громкость и не запускал цикл.
- `SCarSound::UpdateDrive()` теперь при `b_engine_on` проверяет и запускает зацикленные звуки (`snd_engine`, `snd_turbo`, `snd_idle`, `snd_engine_decel`, `snd_engine_heavy`, `snd_blower`). Это самовосстанавливающийся путь: цикл запустится на первом физическом обновлении после того, как звук станет доступен.
- После загрузки выхлоп восстанавливается через `UpdateExhausts()` и `SExhaust::Refresh()` при работающем двигателе. Если воспроизведение приостановлено во время загрузки, проверка продолжится на следующих кадрах. Отдельный цикл повторного запуска в течение 30 кадров удалён на этапе 287.
- Проверка: autotest с реальным сохранением и загрузкой `veh_kamaz` при включённом двигателе. В логе на `net_Spawn`: `idle_play=0` (вызовы при загрузке отброшены); на первом игровом кадре: `idle_play=1`, `engine_play=1`, `idle_vol=1.0`, `exhaust=1/1`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 48: мутанты атакуют машину, а не толкают её

- Причина «мутанты бегают и толкают машину»: `CMonsterEnemyManager::GetTrackingVertex()` возвращал вершину актора под машиной, поэтому `CStateMonsterAttackRun` и групповые attack-run состояния вели мутанта в корпус, а `enemy_inaccessible()` считал цель недоступной.
- `GetTrackingVertex()` для врага в машине теперь кэширует вершину level graph, смещённую на 1 м наружу от ближайшей точки корпуса; `GetNavigationPosition()` для такого случая возвращает позицию этой вершины; `enemy_inaccessible()` не применяет проверку «точка далеко от вершины» к машине.
- Для врага в машине отключены `Attack_On_Run` и `RunAttack`: обычные и групповые состояния атаки переключаются на `AttackRun` → `Melee`. `CMeleeChecker::can_start_melee()` доверяет дистанции до корпуса, а `CStateMonsterAttackMelee` не требует видимости актора через корпус.
- Подавлен урон мутанту от контакта с character scraper: такие контакты приходят с инициатором-актором, поэтому `CPHMovementControl::UpdateCollisionDamage()` обнуляет контакт, если актор находится в машине. Контакт с самой машиной на скорости выше 5 км/ч по-прежнему может задавить мутанта.
- В `CControlAnimationBase::check_hit()` добавлена защита от нулевого направления: при совпадении центров мутанта и цели луч не строится, вместо `normalize()` проверяется дистанция.
- Проверка: autotest со спавном `veh_zaz968`, двух `m_dog_e` и `m_boar_e` при акторе в машине — собаки и кабан переходят в `eStateAttack_Melee`/`ACT_ATTACK`, 15 попаданий по машине за 20 с (до правок — 2–6), ни один мутант не потерял здоровье от контакта; `RESULT: PASS`, `errors=0`.
- Проверки: Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 49: проверка LA

- В LA/Lua-AI (`mob_combat.script`, остальные `mob_*`, `bind_monster.script`, `se_monster.script`) нет веток для машины, `vehicle`, `holder` или `in_car`: система «мутант атакует машину» там не реализована.
- В репозитории отсутствуют LA-скрипты `ph_car.script`, `bind_car.script` и `la_utils.script`; они только упоминаются в документации и перехватчиках. Текущая реализация — C++ в `base_monster`, `monster_enemy_manager`, `melee_checker`, `group_state_attack` и `PHMovementControl`.

### Этап 50: состояние двигателя и фар для офлайн-машины

- Раньше состояние двигателя и фар сохранялось только в клиентских данных машины. Если машина была офлайн в момент сохранения, игрового объекта не было, и после загрузки она появлялась с выключенным двигателем. Отсюда «иногда со звуком, иногда без».
- `CSE_ALifeCar` теперь хранит `Engine`/`Light` в собственном `STATE_Serialize` (отдельный чанк `CSE_ALifeCar::runtime_state`) и инициализирует поля в конструкторе.
- `CCar::SyncServerRuntimeState()` синхронизирует состояние с ALife-объектом: раз в секунду в `UpdateCL()`, при старте/остановке двигателя, при `net_Destroy()` и при сохранении. Так состояние попадает в серверный объект даже если машина уходит в офлайн.
- В `CCar::net_Spawn()` клиентское состояние по-прежнему приоритетно. Если его нет (машина была офлайн), используется `co->Engine`/`co->Light`.
- Проверка: autotest с сохранением/загрузкой `veh_zaz968` при включённом двигателе — перед сохранением `client engine=1 server engine=1`, после загрузки `restore engine=1 lights=1`, серверный объект снова `engine=1`. Debug-ассерты `CPHElement::Deactivate` при выгрузке уровня — известные, воспроизводятся и без нового состояния.
- Проверки: Debug/Release/RelWithDebInfo (xrEngine, xrGame, xrRender_R4) собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 51: машина не чернеет внутри куста

- Причина: `CROS_impl::calc_sun_value()` и `calc_sky_hemi_value()` трассируют лучи от центра объекта. Если машина стоит внутри куста, лучи упираются в статическую листву, `sun_value` и `hemi_value` становятся нулевыми, и динамическая модель машины рисуется чёрной (у неё нет статической lightmap).
- В `IRenderable::renderable` добавлен флаг `pROS_IgnoreFoliage`; `CCar` включает его для себя.
- Для таких объектов `CROS_impl` использует `RayQuery` с callback'ом, который пропускает статические материалы `materials\bush`, `materials\bush_sux`, `materials\leaves`, `materials\foliage` и останавливается на первом твёрдом попадании. Для остальных объектов сохранён быстрый `RayTest` с кэшем.
- Проверки: Debug/Release/RelWithDebInfo (xrEngine, xrGame, xrRender_R4) собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`. Требуется ручная проверка: машина полностью внутри куста, день и ночь, с включёнными и выключенными фарами — модель не должна становиться полностью чёрной.

## Следующие шаги

1. Гейт C: повторная ручная проверка камеры, посадки/высадки, дверей и багажника.
2. UI, 3D-приборы, Lua, MP, save/load.

### Этап 52: надёжный звук двигателя и анимация водителя после загрузки

- Причина пропажи звука: `SCarSound::Init()` при спавне сбрасывает `eCarSound` в `sndOff`, а сохранённое состояние могло восстанавливаться до или после этого сброса. `RestoreEngineAndLights()` теперь всегда входит в `sndDrive`, даже если `b_engine_on` уже установлен; `CCar::UpdateCL()` применяет отложенное состояние из чанка, если оно пришло после `net_Spawn`; `SCarSound::Update()` при `b_engine_on` и `sndOff` сам вызывает `Drive()`. `Drive()` останавливает залипшие `snd_engine_start`/`snd_engine_stop`.
- Причина поломки анимации: `OnChangeVisual()` пересоздаёт `m_vehicle_anims` и возвращает обычные bone callbacks, поэтому после загрузки (смена визуала или аутфита) актёр стоял в машине и смотрел вбок до первого поворота. Добавлен `CActor::ReapplyVehicleVisual()`: после `OnChangeVisual()` он снова ставит `VehicleHeadCallback`, проигрывает `steering_torso_idle`/`steering_legs_idle` (или текущий steering-цикл) и сбрасывает кэш анимаций. `g_SetAnimation()` не перебивает машину, пока актёр сидит в ней.
- `on_requested_spawn()` больше не пишет мировой yaw машины в `r_torso.yaw`: в машине yaw торса относительный, мировой yaw хранится в `r_model_yaw`.
- Проверка: autotest с реальным save/load `veh_zaz968` — после загрузки `restore engine=1`, `sound=sndDrive`, `idle_play=1`, `idle_vol=1.0`, `eng_play=1`; после принудительного `OnChangeVisual()` в машине `vehicle_head=1`, обычная анимация не перебивает steering idle. Debug `CPHElement::Deactivate isActive()` при выгрузке уровня — прежние assert'ы, не связанные с изменением.
- Проверка: сборка Debug/Release/RelWithDebInfo (xrEngine, xrGame, xrRender_R4); общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 53: импульс при атаке мутантов по машине

- `CCar::HitFrom()` отправляет `GE_HIT` с `boneID = BI_NONE`, поэтому `CPHShell::applyHit()` сразу выходит и переданный импульс не двигал кузов. Ближний бой и fast gravi по машине наносили только урон (а при нулевой `wound_immunity` — вообще ничего).
- Добавлен `CCar::HitFromCreature()`: он по-прежнему отправляет обычное событие урона, но физический толчок применяет отдельно через `CCar::ApplyPush()`.
- `ApplyPush()` переводит удар в импульс: `momentum = impulse * 8 + масса_атакующего * 3` кг·м/с, ограничивает его `2400` кг·м/с и делит на массу машины. Поэтому тяжёлый `veh_kamaz` (10100 кг) реагирует в разы слабее `veh_zaz968` (1370 кг), а масса монстра входит в толчок напрямую: тело псевдогиганта (5000 кг) добавляет `15000` кг·м/с и упирается в потолок.
- Множитель `mutant_hit_impulse_factor` (по умолчанию `1.0`, ограничен диапазоном `0..5`) читается из секции машины в `misc/vehicles.ltx`; в `[m_car_base]` он задаёт общее значение, а конкретная модель или класс может переопределить его. Множитель применяется к моменту до потолка: `0` отключает толчок, значения больше `1` усиливают реакцию.
- Толчок применяется в точке кузова, ближайшей к атакующему, на средней высоте кузова: горизонтальное смещение даёт реалистичный рыскающий момент, а укус на уровне колёс не переворачивает машину. Направление нормализуется, вертикальная составляющая масштабируется `GravityFactorImpulse()`; точка переводится в пространство машины и передаётся в `applyImpulseTrace`.
- `CActor::HitCar()` теперь вызывает `HitFromCreature()`. Fast gravi снова передаёт штатные `100` и при атаке по машине получает ограниченный толчок; gravi-волна burer по-прежнему передаёт `0` в событие урона и использует отдельный толчок `Gravi_Impulse_To_Car`, который теперь зависит от массы машины (см. этап 54).
- Проверка: `veh_zaz968` (1370 кг), актёр (80 кг), импульс `100` — momentum `1040`, скорость `0.759 м/с`, смещение `0.20 м`; тот же удар псевдогигантом (5000 кг) — momentum `2400` (потолок), скорость `1.752 м/с`, смещение `2.76 м`; `veh_kamaz` (10100 кг) от актёра — momentum `1040`, скорость `0.103 м/с`, смещение `0.038 м`; от псевдогиганта — momentum `2400`, скорость `0.238 м/с`. Debug/Release/RelWithDebInfo собраны; общий autotest и stage 3 — `RESULT: PASS`, `errors=0`.

### Этап 54: масса машины в gravi-волне burer

- `CBurer::PushGraviCar()` больше не даёт всем машинам одинаковые `4 м/с`: базовая скорость волны увеличена в 3 раза до `12 м/с`, а фактическая скорость считается как `WaveSpeed * 1400 / (0.5 * масса_машины + 0.5 * 1400)`, где `1400 кг` — опорная масса.
- Параметр `Gravi_Impulse_To_Car` полностью убран из burer: он больше не читается из секции монстра, поле `impulse_to_car` удалено. Вместо него в `misc/vehicles.ltx` добавлен пер-машинный множитель `burer_gravi_impulse_factor` (по умолчанию `1.0`, диапазон `0..5`), который масштабирует базовые `12 м/с` до расчёта массы.
- Масса учитывается только наполовину: при множителе `1.0` для `veh_zaz968` (1370 кг) скорость `12.13 м/с`, для `veh_kamaz` (10100 кг) — `2.92 м/с`; при полном учёте массы Kamaz получил бы `1.66 м/с`. При `burer_gravi_impulse_factor = 0.5` ZAZ получает `6.07 м/с`.
- Проверка: gravi-волна burer, `veh_zaz968` — скорость `12.13 м/с`, `max_move 3.99 м`; `veh_kamaz` — скорость `2.92 м/с`, `max_move 0.33 м`; с множителем `0.5` ZAZ — `6.07 м/с`, `max_move 1.45 м`. Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 55: защита от двойного урона при столкновении

- `CPHCollisionDamageReceiver::CollisionHit()` теперь поддерживает кулдаун: после принятого удара последующие попадания в течение `collision_hit_cooldown` секунд игнорируются. Это устраняет двойной урон, когда несколько соседних коллизий кузова срабатывают в одном кадре или подряд.
- Новый ключ `collision_hit_cooldown` (по умолчанию `0.1` с) читается из `[car_definition]` и добавлен в `veh_base.ltx` → `[veh_base_car_definition]`, поэтому наследуется всеми машинами. Для остальных получателей `CPHCollisionDamageReceiver` (breakable/destroyable) значение по умолчанию `0` — их поведение не меняется.
- Проверка: drop-тест Niva с 20 м при временно сниженном пороге `0.001` — без кулдауна `3340` принятых ударов, здоровье `1.0 → 0.634`; с кулдауном `0.1` — `4` удара, здоровье `1.0 → 0.994`. Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 56: задержка idle-звука при запуске двигателя

- `SCarSound::UpdateDrive()` вызывается из `UpdateStarting()` каждый кадр, но безусловно запускал все loop-звуки при `b_engine_on`. Из-за этого `snd_idle` стартовал в первом же кадре, обходя `engine_start_delay`.
- Теперь принудительный запуск loop-звуков в `UpdateDrive()` выполняется только вне состояния `sndStarting` или после `time_state_start + engine_start_delay`. Восстановленный из save работающий двигатель (`sndOff`/`sndDrive`) по-прежнему стартует сразу.
- Проверка: `veh_zaz968`, `engine_sound_start_dellay = 0.5`; старт двигателя — `t=31428`, `engine_start_delay = 1538 мс`, первый `snd_idle.play` — `t=32968` (через 1540 мс). Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 57: кулдаун столкновений не блокирует урон

- В `CPHCollisionDamageReceiver` добавлен виртуальный `CollisionHitStartsCooldown()`: кулдаун стартует только для удара, который действительно нанесёт урон. `CCar` отклоняет колеса, уже мёртвую/уничтоженную машину, `rs_car_god` и машины с `strike_immunity = 0`.
- Отметка времени кулдауна теперь ставится после `u_EventSend()`, а не до отправки. Колесо больше не может «съесть» следующим ударом кузова.
- Проверка: drop-тест Niva с 20 м при временно сниженном пороге `0.001` — при `strike_immunity = 0.012` 4 принятых удара, здоровье `1.0 → 0.9939`; при `strike_immunity = 0.0` — 3023 удара, кулдаун не запускался ни разу, здоровье осталось `1.0`. Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 58: огонь не глушит двигатель, аномалии реагируют на кузов

- `CMosquitoBald::Affect()` больше не вызывает `CCar::HitEngine()` для типов урона `burn`, `light_burn`, `chemical_burn`. Костёр и огневые/кислотные аномалии по-прежнему наносят урон кузову, но не снижают `m_current_engine_power`/RPM и не глушат двигатель. Остальные типы сохраняют прежний урон двигателю.
- Для машины расстояние до аномалии считается от ближайшей точки кузова `CCar::GetNearestPoint(zoneCenter)`, а не как `Position() - Radius()`. Это убирает срабатывание от большого bounding sphere машины.
- `CAnomalyZone::feel_touch_contact()` для машин проверяет пересечение OBB кузова (`BoundingBox()` + `XFORM()`) с реальными shape-формами зоны (сфера/бокс) вместо `CCF_Shape::Contact()`, который использовал bounding sphere объекта. Зона регистрирует машину только при касании кузова; `CMosquitoBald::UpdateSecondaryHit()` использует то же расстояние до ближайшей точки кузова.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: костёр/термальная аномалия не меняют обороты и не глушат двигатель; аномалия начинает действовать только при касании кузова; шоковые/гравитационные аномалии и удары мутантов не изменились.

### Этап 59: collision-урон только у гравитационных аномалий

- `CMosquitoBald::Affect()` больше не принудительно переводит урон по машине в `eHitTypeStrike`. Теперь fire/acid/shock/explosion-аномалии передают машине свой штатный тип урона (`light_burn`, `chemical_burn`, `shock`, `explosion` и т.д.), и `CCar::Hit()` применяет соответствующую иммунность. Это не collision-урон.
- Масс-масштабирование `MassScale * hit_anomaly_scale` осталось только для аномалий, у которых `hit_type = strike`: гравитационные секции `zone_mine_gravitational` (`CMincer` и `ZS_MBALD`-секция) и другие strike-зоны. У `zone_teleport` тоже `strike`, но `max_start_power = 0`, поэтому урона по машине он не наносит.
- Огонь по-прежнему не вызывает `HitEngine()`; правило из этапа 58 сохранено.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: костёр/термальная/кислотная/электрическая аномалии не наносят strike-урон машине; гравитационные аномалии и гравитационные мины продолжают наносить collision-урон.

### Этап 60: звуки столкновений машины из vehicles.ltx

- В `[m_car_base]` (`H:\IXRAY\ixr_addons\carpack\configs\misc\vehicles.ltx`) добавлен ключ `collision_sounds = car_collision_sounds`. Секция `[car_collision_sounds]` задаёт пары материалов `материал машины|материал препятствия` и списки звуков `material\car\collide\...`.
- `CCar::LoadCollisionSounds()` читает эту секцию в `CCar::ParseDefinitions()` и заменяет `SGameMtlPair::CollideSounds` только для явно перечисленных пар. Пустое значение или отсутствующая пара оставляют звуки из `gamemtl.xr`. Секция загружается один раз на весь уровень.
- Пары с `objects\car_wheel` пропускаются: колёса используют собственную систему звуков шин.
- Для столкновений с динамическими объектами звук теперь выбирается в `CCar::CarBodySurfaceCallback()` по тем же material pair из `GMLib`: учитывается относительная скорость по нормали контакта (порог `1 м/с`) и кулдаун `150 мс`. Контакты собственных колёс машины пропускаются по `WheellCollisionCallback`; пары, не переопределённые в `vehicles.ltx`, берут `CollideSounds` из `gamemtl.xr`.
- Проверка: `veh_zaz968`, лог `* [veh_zaz968] collision_sounds: overridden 22 material pairs from 'car_collision_sounds'`; два `veh_zaz968` при падении дали динамические контакты `objects\car_cabine | objects\car_cabine` (скорость `4.49 м/с`) и `objects\car_cabine | objects\car_wheel` (`1.10`/`1.32 м/с`). Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: удары кузовом о бетон/асфальт/металл/дерево и динамические объекты используют `material\car\collide`/`gamemtl.xr`; звуки шин не изменились. Резервная копия `vehicles.ltx`: `H:\BACKUP\carpack_vehicles_2026-11-11_21-40-32.zip`.

### Этап 61: looped CollideParticles не роняют игру

- `CCarParticlesPlayCall` и `CPHParticlesPlayCall` создавали частицы через `Particles::Details::Create(ps_name, true)`. Для `vehiclefx\generic_scratch_01` (пара `objects\car_wheel | objects\large_furniture`) система оказалась looped, и `CParticlesObject` падал с `Can't set auto-remove flag for looped particle system`.
- Добавлен `Particles::Details::CreateOneShot()`: создаёт объект без auto-remove, затем включает auto-remove; looped-системам задаётся искусственная жизнь `1000 мс`, чтобы они не висели вечно. Оба collision-колбэка переведены на него.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: сбивание крупных объектов машиной (`objects\large_furniture`) не роняет игру, частица `vehiclefx\generic_scratch_01` проигрывается и удаляется.

### Этап 62: выход из машины, лежащей на боку или крыше

- `CCar::SDoor::GetExitPosition()` теперь считает выход заблокированным не только по лучу в статику, но и при `pcar->XFORM().j.y < 0.5` — машина на боку/крыше. Двери в таком положении недоступны, даже если горизонтальный луч упирается в пустоту.
- Точка выхода в этом случае строится в мировых координатах над выбранной дверью: X/Z берутся из мирового центра двери (`pf.c`), Y — из AABB кузова (`WorldBox.max.y + 1.0`). Если AABB недоступен, Y считается как `Position().y + Radius() + 1.0`. Больше не используется локальный `m_sits_transforms.c + 1.6`, который при крене уводил актёра внутрь салона, и не используется центр кузова.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: положить машину на бок, выйти от третьего лица — актёр должен появиться над машиной, а не внутри салона над сиденьем.

### Этап 63: повторное открытие приоткрытой двери в состоянии `opened`

- Выход от третьего лица теперь проверяет не только `state == opened`, но и физическое положение двери через `SDoor::IsFullyOpen()`: угол шарнира сравнивается с `opened_angle`. Дверь может оставаться в состоянии `opened`, но физически приоткрыться — тогда `IsFullyOpen()` возвращает `false`.
- Для такого случая добавлен `SDoor::Reopen()`: сбрасывает таймеры, при необходимости активирует joint в текущей позе двери, ставит `opening` и снова выдаёт положительный момент. Если дверь была `closed`, вызывается `ClosedToOpening()` (звук, воздушное сопротивление).
- Предыдущие попытки исправления (сброс таймеров для `closing`/`opening` и ожидание в `UpdateCL`) убраны: они не решали случай `state == opened` с физически приоткрытой дверью.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон: довести дверь до состояния `opened`, оставить её приоткрытой и выйти от третьего лица — дверь должна открыться заново.

### Этап 64: `time_to_explosion = 0` отключает фитиль

- `CDelayedActionFuse::Initialize()` теперь при `time <= 0` полностью сбрасывает флаги и таймеры: `flInitialized` не ставится, `CheckCondition()`/`Update()` не срабатывают, а уже запущенный фитиль отменяется. Раньше при нуле флаг `flInitialized` оставался, и фитиль мог сработать при нулевом условии.
- Активная `veh_base.ltx` использует `time_to_explosion = 0`, поэтому задержанного взрыва у машин теперь нет.
- Проверка: спавн `veh_zaz968`, лог `time_to_explosion=0.000000 fuse_initialized=0`; Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 65: состояние звука двигателя после загрузки

- `SCarSound::Update()` теперь при `b_engine_on` выходит из устаревших состояний `sndStoping`/`sndStalling` через `Drive()`. Раньше сохранённый/сетевой `Stop()` мог оставить звук в состоянии остановки, и глушение/затухание играло поверх работающего idle.
- `RestoreEngineAndLights()` сбрасывает `m_engine_drive`, `m_engine_state_scale`, `m_idle_state_scale`, `m_engine_rpm_scale` и `m_engine_idle_volume_scale` при каждом восстановлении работающего двигателя, а не только когда `b_engine_on` ещё был false. Иначе при раннем `SyncRead`/повторном restore idle-слой мог остаться приглушённым.
- `SCarSound::Init()` при уже включённом двигателе сразу вызывает `Drive()`, а `SCarSound::Start()` гасит залипший `snd_engine_stop`. Это закрывает гонку, когда `Init()`/`Start()` приходят после восстановления состояния.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`. Нужен ручной прогон save/load с работающим двигателем и с машиной, загруженной в выключенном состоянии.

### Этап 66: shock/chemical burn иммунитеты машин равны burn

- Во всех активных конфигах машин (`H:\IXRAY\ixr_addons\carpack\configs\models\vehicles\*.ltx`, кроме `veh_btr_u_01.ltx` и папок `backup*`) значения `shock_immunity` и `chemical_burn_immunity` выставлены равными `burn_immunity` этой же машины. Затронуто 53 файла; `veh_zaz_u_02.ltx` уже имел равные значения.
- Базовый `veh_base.ltx` обновлён с `shock/chemical = 0.07` на `0.04`, чтобы машины без собственного override тоже получили равенство.
- `veh_btr_u_01.ltx` оставлен исключением: `burn = 0.5`, `shock = 0.0`, `chemical = 0.0`.
- Проверка: скриптовая проверка всех активных файлов — расхождение осталось только у `veh_btr_u_01.ltx`; autotest со спавном `veh_zaz968` — `RESULT: PASS`, `errors=0`. Резервная копия: `H:\BACKUP\carpack_vehicles_immunities_2026-11-12_00-22-56.zip`.

### Этап 67: удержание открытых дверей на уклоне

- `linear_factor`/`angular_factor` — это воздушное сопротивление, то есть момент, пропорциональный угловой скорости. В покое он равен нулю и не может удержать дверь против силы тяжести на уклоне; увеличение этих коэффициентов только замедляет закрывание.
- Для открытых дверей теперь используется статическое удержание через мотор шарнира: `dParamFMax = hold_torque`, `dParamVel = 0`. Это аналог трения покоя, которое не даёт гравитации провернуть дверь.
- `hold_torque = torque * hold_torque_factor`. Множитель задаётся в `[doors]` модели (`hold_torque_factor`, по умолчанию `1`) и может быть переопределён в секции конкретной кости двери. В активном `H:\IXRAY\ixr_addons\ixray-definitive-car-pack-addon\configs\models\vehicles\veh_base.ltx` сейчас задано `hold_torque_factor = 0.05`; при необходимости момент удержания увеличивается этим множителем.
- Для не-`spring_loaded` дверей удержание переустанавливается каждый кадр, пока машина стоит или движется медленнее `0.5` м/с. Раньше ветка движения при `GetVelocityM() > 0.01` заменяла удержание почти нулевым моментом; после остановки он не восстанавливался, и дверь закрывалась под действием гравитации.
- `spring_loaded` двери после достижения полностью открытого положения тоже переводятся в режим `NeutralTorque(hold_torque)` и остаются в списке обновления. Если уклон или столкновение сдвигает дверь с ограничителя, она снова подталкивается к нему прежним слабым пружинным моментом `torque / 5`.
- `NeutralTorque()` теперь явно включает элемент двери перед установкой параметров мотора, как это уже делал `ApplyTorque()`.
- Проверка: Debug/Release/RelWithDebInfo собраны, общий autotest — `RESULT: PASS`, `errors=0`.

### Этап 68: анимации водителя по driver_animation_type

- `SVehicleAnimCollection::Create()` теперь загружает полные циклы `steering_idle_<type>_0..2`, `steering_idle_<type>_ls` и `steering_idle_<type>_rs` вместо одинаковых `steering_torso_*`/`steering_legs_*` для всех типов. Поэтому `driver_animation_type = 1` использует `steering_idle_1_*`, а не набор типа 0.
- `AttachVehicle()`, `ReapplyVehicleVisual()` и `steer_Vehicle()` проигрывают только `idles[0]`, как в LA. Раньше одновременно запускались `idles[0]` и `idles[1]`.
- `idles_num` сбрасывается при повторном `Create()` и считает только валидные циклы. Если для типа нет полного набора, `idles[0]`/`steer_left`/`steer_right` откатываются на `steering_idle_0_*`.
- `SActorVehicleAnims::TYPES_NUMBER` увеличен с 2 до 4, чтобы принимать наборы 0..3, как в LA. В текущем `resources.db0` есть только наборы 0 и 1, поэтому 2/3 пока откатываются на тип 0; после обновления ресурсов они начнут использоваться без правок кода.
- Проверка: временный лог при старте актёра показал для типа 0 `idles=3`, для типа 1 `idles=2`; все `idle0/idle1/left/right` валидны. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 69: удержание дверей на скорости

- Добавлен `[doors] hold_at_speed` (`bool`, по умолчанию `false`) и одноимённый per-door ключ. При `true` открытая не-`spring_loaded` дверь удерживается `NeutralTorque(hold_torque)` при любой скорости, а не только ниже `0.5` м/с.
- В активном `veh_base.ltx` (`ixray-definitive-car-pack-addon`) выставлено `hold_at_speed = true`; `hold_torque_factor` там равен `0.05`.
- Проверка: лог `SDoor::Init()` подтвердил `factor=0.050000 at_speed=1`; autotest — `RESULT: PASS`, `errors=0`.

### Этап 70: release-сборка без отладочных команд машин

- `rs_car_unlimitedfuel`, `rs_car_god`, `rs_car_repair`, `rs_car_refuel` регистрируются только под `#ifndef MASTER_GOLD`, как `g_god`.
- Проверка: в `Release/xrGame.dll` строк этих команд нет; в `Debug` и `RelWithDebInfo` они присутствуют. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 71: выбор набора анимаций водителя

- В `[animations]` добавлен `driver_animation_set`:
  - `new` — наши партиальные анимации: `steering_torso_idle` + `steering_legs_idle`, руль `steering_torso_ls`/`steering_torso_rs` (по умолчанию);
  - `old` — старые анимации LA: `steering_idle_<type>_*`, full-body.
- `SVehicleAnimCollection` теперь хранит `idle_layers` и проигрывает нужное число idle-слоёв: 2 для `new`, 1 для `old`.
- `SActorVehicleAnims` хранит два набора коллекций (`m_vehicles_type_collections` и `m_vehicles_old_type_collections`); выбор идёт через `CCar::UseOldDriverAnimations()`.
- В активном `veh_base.ltx` (`ixray-definitive-car-pack-addon`) выставлено `driver_animation_set = new`.
- Проверка: лог показал `set=new` с двумя слоями и `set=old` (type 0 — 3 idles, type 1 — 2 idles); autotest — `RESULT: PASS`, `errors=0`.

### Этап 72: открытые двери не мешают переводу машины в disable

- `NeutralTorque()` больше не вызывает `PSecond_element()->Enable()`. Этот вызов активировал физический объект машины каждый кадр, из-за чего машина с открытыми дверями не засыпала и слегка дёргалась на месте.
- Статическое удержание двери применяется один раз при переходе в состояние покоя (`hold_applied`), а не каждый кадр. `ApplyTorque()` сбрасывает флаг, поэтому после движения удержание восстанавливается один раз при остановке.
- `spring_loaded` двери после завершения пружинного хода один раз получают `NeutralTorque(hold_torque)` (если полностью открыты) или слабый пружинный момент, после чего удаляются из `m_doors_update`, как раньше.
- Проверка: временно все 4 двери `veh_zaz968` принудительно открывались при спавне. В логе `shell` менялся с `1` на `0` после затухания скорости, `speed=0.0000`, `open_doors=4`; autotest — `RESULT: PASS`, `errors=0`.

### Этап 73: return_force не мешает переводу машины в disable

- `CCar::UpdateReturnBones()` больше не вызывает `CPhysicsElement::setTorque()` каждый шаг. Тот метод вызывает `dBodyEnable()` и `m_shell->EnableObject(0)`, поэтому машины с `return_force` (Gaz66, Kamaz) не засыпали и дёргались на месте.
- В `CPhysicsElement` добавлен виртуальный `setTorqueNoWake()`. Реализация в `CPHElement` пишет момент через `dBodySetTorque()`, применяет `BodyCutForce()` с лимитами элемента, но не включает тело и физическую оболочку.
- Проверка: `veh_gaz66` с `[kabina] return_force = 120000`; в логе `shell` менялся с `1` на `0`, скорость `0.0000`; autotest — `RESULT: PASS`, `errors=0`.

### Этап 74: возвращено удержание spring_loaded дверей

- Для `spring_loaded` дверей после завершения хода снова применяется прежний слабый пружинный момент `ApplyTorque(torque / 5.f, a_vel)` и дверь удаляется из `m_doors_update`.
- Ранее в этом месте ставился `NeutralTorque(hold_torque)`, а `hold_torque_factor` в активном конфиге равен `0.05`, то есть удержание было в 4 раза слабее прежнего пружинного момента. Из-за этого spring-двери переставали держаться открытыми.
- Проверка: `veh_zaz968`, spring-двери `front_door` и `back_door` открывались после спавна и оставались в состоянии `opened` с углами `0.785` и `0.960` при `limit` `0.750`/`0.925`; после `shell=0` двери оставались открытыми. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 75: отложенный взрыв при нулевом здоровье

- В `[car_definition]` (`veh_base.ltx`) `time_to_explosion` теперь задаёт задержку в секундах от нулевого здоровья до взрыва. Активное значение — `20`; `0` означает взрыв сразу.
- `CCar::Die()` больше не вызывает `CarExplode()` сразу. `SetfHealth()`/`ApplyDamage(3)`/`Hit()` запускают таймер через `StartExplosionTimer()`.
- `CDelayedActionFuse` инициализируется с `critical_condition = 0`, поэтому работает как чистый таймер и не сливает здоровье. По истечении `CCar::shedule_Update()` вызывает `CarExplode()`.
- Пока здоровье равно нулю, играет `car_damage_particles3` из `particle_bones3`. В активном `veh_base.ltx` задано `explosions\campfire_big` и `root`; ключи можно переопределять в секции `[damage_particles]` конкретной машины.
- Ремонт (`SetfHealth > 0`) отменяет таймер и останавливает огонь через `StopExplosionTimer()`.
- Таймер сохраняется в клиентском `save`/`load`, чанке `CCar::explosion_state` и серверном `CSE_ALifeCar::explosion_state` (`Exploded`, `ExplosionPending`, `ExplosionTime`). При загрузке остаток времени восстанавливается; старые сохранения без этих полей начинают новый таймер.
- Проверка: `veh_zaz968`, здоровье 0 на `t=5`, огонь `fire=1`, взрыв на `t=25` при задержке 20 с. Для `veh_gaz66` ремонт на `t=10` дал `pending=0`, `fire=0`, взрыва не было. Save/load: до сохранения остаток `16.8` с, после загрузки — `17.0` с, огонь продолжился, взрыв произошёл после отсчёта. Debug-ассерт `CPHElement::Deactivate isActive()` при выгрузке уровня — прежний, не связан с этим этапом.

### Этап 76: сохранение дыма при ремонте и ремонт из багажника

- `CCarDamageParticles::Stop1/Stop2/Stop3()` теперь останавливают частицы по имени системы, а не по `sender_id` + кости. Раньше `Stop3()` с `particle_bones3 = root` останавливал и `car_damage_particles2`, потому что обе системы висели на `root` с одним `ID` машины; при этом `m_playing2` оставался `true`.
- Теперь при ремонте из состояния горения до здоровья ниже `0.33` дым `car_damage_particles2` продолжает играть. Если здоровье поднимается выше `0.33`, дым останавливается и снова запускается при повторном падении ниже порога.
- Ремонт и заправка из багажника: `CUIActorMenuBase::GetCarForActions()` возвращает машину актёра или машину-партнёра в режиме багажника (`mmDeadBodySearch`). `PropertiesBoxForCar()`, `TryCarRepair()` и `TryCarRefuel()` используют его вместо `GetActorCar()`.
- Проверка частиц: `health=0.20` → `p2=1`; `health=0` → `p2=1, p3=1`; ремонт до `0.20` → `p3=0, p2=1`; `health=0.50` → `p2=0`; повторное `0.20` → `p2=1`. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 77: топливо и ремонт после нулевого здоровья

- Из `CCar::ApplyDamage(3)` убрано `m_fuel = 0.f`. Топливо больше не обнуляется при переходе здоровья в ноль; оно обнуляется только при фактическом `CarExplode()`.
- `CCar::RepairFromItem()` теперь считает ремонт от `max(GetfHealth(), 0.f)`. Раньше у горящей машины здоровье было `-1`, и один ремонтный предмет добавлял только долю от максимума к `-1`, оставляя здоровье отрицательным: предмет расходовался, а таймер взрыва не отменялся.
- Проверка: `health=0.00`, `fuel=5.00`, `pending=1` → `RepairFromItem()` → `repaired=1`, `health=0.50`, `fuel=5.00`, `pending=0`. Топливо сохранилось, таймер отменён.
- Остальные сбросы (свет, звук, `CPHDestroyable`, `b_exploded`) выполняются только в `CarExplode()`, а не при нулевом здоровье; двери и колёса ремонтируются отдельно. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 78: переключатель legacy-фитиля

- В `[car_definition]` добавлен параметр `zero_health_explosion_timer`. По умолчанию его нет — `false`, то есть старые конфиги продолжают работать по прежней схеме.
- `true` (новый режим): `time_to_explosion` — чистый таймер от нулевого здоровья, огонь `car_damage_particles3`, здоровье не сливается.
- `false`/нет (legacy): `CDelayedActionFuse` инициализируется с `DamageLevelToHealth(2)`, как в оригинале. При падении здоровья до `1/3` фитиль поднимает его обратно к порогу и сливает по линии до нуля за `time_to_explosion` секунд; при нуле машина взрывается. `Die()` в legacy взрывает машину сразу. Топливо при нулевом здоровье не обнуляется — только при фактическом `CarExplode()`.
- Для legacy-конфигов без `time_to_explosion` сохранён оригинальный запас `120` секунд; новый режим в этом случае взрывает сразу.
- `CDamagableItem::DamageLevel()` получил допуск `1e-4` при переводе здоровья в уровень. Без него здоровье ровно на пороге `1/3` считалось уровнем 1 из-за `1.9999999` во float, и legacy-фитиль сразу сбрасывался. `CCar::ApplyDamage()` теперь фиксирует уровень до эффектов, как оригинальный код, поэтому запуск фитиля не повторно входит в `ApplyDamage(2)`.
- Проверка legacy: `veh_zaz968`, `SetfHealth(0.2)` на `t=3` → фитиль активен, здоровье `0.333`, затем линейно `0.32…0.02`, взрыв на `t=23`; `p3=0`. Проверка нового режима: здоровье 0 на `t=3` → `pending=1`, `p3=1`; ремонт на `t=5` отменил таймер; повторный 0 на `t=7` → взрыв на `t=27`. Autotest — `RESULT: PASS`, `errors=0`.
- В активном `veh_base.ltx` параметр возвращён в `zero_health_explosion_timer = true`.

### Этап 79: звук взрыва машины

- Причина молчания: `CExplosive::Load(ini, "explosion")` для машины читает модельный user data, но `HUD_SOUND_COLLECTION_LAYERED::LoadSound(CInifile const*, ...)` в обычной ветке вызывал `HUD_SOUND_COLLECTION::LoadSound(const char*, ...)`, а тот искал `snd_explode` в глобальном `pSettings`. В глобальных конфигах секции `[explosion]` машины нет, поэтому звук не загружался: `item=1`, `count=0`.
- Гранаты и другое оружие работали, потому что у них `CExplosive::Load(section)` сразу читает глобальный `pSettings`.
- Добавлены перегрузки `HUD_SOUND_ITEM::LoadSound(CInifile const*, ...)` и `HUD_SOUND_COLLECTION::LoadSound(CInifile const*, ...)`. Слоистый загрузчик для модельного `ini` теперь передаёт его во все вложенные вызовы, включая `snd_N_layer`.
- В LA `CExplosive` хранит обычный `ref_sound sndExplode`, создаёт его через `ini->r_string(section, "snd_explode")` и играет через `Sound->play_at_pos(sndExplode, 0, pos, false)`, поэтому звук сразу получает позицию взрыва.
- В нашем слоистом пути вызов с `allowOverlap = true` уходил в `play_no_feedback`. У нового `ref_sound` ещё нет слота микшера (`slot() == 0`), поэтому `Mixer::PlayNoFeedback` не применял переданные позицию и громкость: звук стартовал в начале координат и был не слышен. Взрыв теперь играется с `allowOverlap = false`, то есть через `play_at_pos`, как в LA.
- Проверка: до исправления загрузки `[expl snd] explosion item=1 count=0 data=0`, после — `item=1 count=1 data=1`; после перехода на `play_at_pos` — `[expl play] item=1 playing=1 pos=264.23,19.40,550.84`. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 80: учёт проигрывания слоистого звука взрыва

- После перехода на `m_layered_sounds` старый `CExplosive::IsSoundPlaying()` всё ещё проверял неиспользуемый `ref_sound sndExplode`, поэтому всегда возвращал `false`. `CCar::CanRemoveObject()` из-за этого мог удалить машину сразу после взрыва, обрезав звук.
- `IsSoundPlaying()` теперь ищет `sndExplode` и `sndExplodeIndoor` в `m_layered_sounds` и проверяет их `playing()`. Неиспользуемый `ref_sound sndExplode` удалён.
- Autotest — `RESULT: PASS`, `errors=0`.

### Этап 81: область действия правок звука взрыва

- Загрузка звука для глобальных `CExplosive::Load(section)` (гранаты, ракеты, взрывные предметы) не менялась: перегрузки `HudSound` с `ini = pSettings` повторяют прежнюю логику.
- Воспроизведение теперь выбирается по источнику: для модельного `ini` (машины, вертолёты) `allowOverlap = false`, то есть `play_at_pos` с позицией взрыва; для глобального `pSettings` остаётся прежний `allowOverlap = true`, то есть `play_no_feedback`.
- `IsSoundPlaying()` используется только в `CCar::CanRemoveObject()`, поэтому его исправление влияет только на машины.
- Неиспользуемый `ref_sound sndExplode` удалён; других обращений к нему не было.
- Autotest — `RESULT: PASS`, `errors=0`.

### Этап 82: остановка двигателя и звук горения

- При здоровье `0` двигатель теперь глохнет: `CCar::SetfHealth()` вызывает `Stall()`, а `CCar::StartEngine()` не запускает машину при `GetfHealth() <= 0`.
- `RestoreEngineAndLights()` не восстанавливает работающий двигатель у мёртвой машины после загрузки.
- В `[car_sound]` добавлен необязательный `fire_sound`. Если он задан, при нулевом здоровье играется зацикленный звук горения; при ремонте и взрыве он останавливается. Для теста в активном `veh_base.ltx` указан `ambient\fire2`.
- Проверка: `health=0`, `engine=0`, `fire=1`, повторный `StartEngine()` не запускает двигатель; после взрыва `fire=0`. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 83: невидимые коллайдеры после взрыва

- `characters_scraper_shell` (кинематический compound для расталкивания персонажей) удалялся только при выходе машины из игры, но не в `CCar::net_Destroy()`, поэтому после взрыва оставался невидимый коллайдер. Добавлен `DestroyCharacterScraper()`; он вызывается после взрыва, в `net_Destroy()` и деструкторе.
- `veh_empty` в движке больше не выделяется в отдельное исключение: модель будет исправлена на стороне контента.
- Проверка: после взрыва `scraper=0`. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 84: турели и автоматическая трансмиссия

- `CCarWeapon::LoadParams()` теперь по умолчанию включает `unlimited_ammo` (`true`, если ключ не задан). В активном `veh_base.ltx` `unlimited_ammo` и `unlimited_ammo_1` также выставлены в `true`.
- Добавлена консольная команда `rs_car_auto_transmission` (по умолчанию `1`). Она заменяет параметр `auto_transmission` из конфига машины: при `0` автоматическое переключение передач отключено, при `1` включено; значение читается в логике переключения, поэтому меняется без перезагрузки машины.
- Autotest — `RESULT: PASS`, `errors=0`.

### Этап 85: правки пользователя

- Скрытые кости машины сохраняют исходную позицию (`CKinematics::LL_SetBoneVisible`), чтобы вершины фар не схлопывались в петлю двери/багажника.
- Добавлен анти-спам звука клапана: `m_engine_idle_time` не даёт повторно запускать `valve` в течение нескольких кадров после перехода в `drive`.
- Autotest — `RESULT: PASS`, `errors=0`.

### Этап 86: скрытие визуала оружия при входе в машину

- `setVisible(false)` не скрывал оружие на спине, потому что `CInventoryOwner::renderable_Render()` вручную рисует активный предмет и оружие из слота 3, обходя флаги видимости.
- `CActor::renderable_Render()` теперь не вызывает этот путь, пока `m_holder != nullptr`, поэтому при входе в машину оружие исчезает сразу, без ожидания анимации убирания в руки/на спину.
- Autotest — `RESULT: PASS`, `errors=0`.

### Этап 87: стабилизация машины, на которой стоит игрок

- `CCar::UpdatePhDataObjects()` каждый физический шаг вызывал `characters_scraper_shell->Enable()`. Это активировало кинематический scraper-шелл (и связанный остров) и было одним из источников постоянного пробуждения машины.
- Теперь `characters_scraper_shell->Enable()` вызывается только при наличии водителя (`Owner() != nullptr`). `SetTransform`/`Update` остаются, но без повторной активации.
- Включение элементов `engine_door`/`headlight_hideaways` теперь выполняется только если основной shell активен и тело элемента действительно выключено, чтобы не будить машину каждый кадр.
- Проверка: эти изменения уменьшают число пробуждений, но сами по себе не убирают микроколебания под весом актёра; остаточная проблема решена на этапе 88. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 88: стабилизация машины без отключения anti-gravity

- Anti-gravity остаётся включённой всегда; переключение по наличию водителя убрано.
- В `CCar::PhDataUpdate()` добавлено затухание остаточной скорости корневого элемента, когда кузов уже почти стоит: при линейной скорости `< 0.2 м/с` и угловой `< 0.2 рад/с` вертикальная линейная и угловая скорости умножаются на `0.9` каждый физический шаг. Горизонтальная скорость и вращение колёс не затрагиваются.
- Это гасит микроколебания шарнирной подвески под весом актёра и даёт shell штатно уйти в сон. Anti-gravity при этом не меняется.
- Демпфирование включено только при активной anti-gravity. При `rs_car_anti_gravity 0` оно отключается: машина с полным весом и усиленной подвеской сама затухает без дополнительного гашения.
- Для тестов в Debug и RelWithDebInfo добавлена команда `rs_car_anti_gravity` (по умолчанию `1`). `rs_car_anti_gravity 0` отключает anti-gravity без перезапуска.
- При `rs_car_anti_gravity 0` у колёсных hinge2-шарниров spring и damping из OGF-модели увеличиваются в 2 раза, а сцепление шин с поверхностью (`sp.mu` и `sp.mu2`) уменьшается в 2 раза. При `1` значения возвращаются. Масштаб хранится в `SWheel::spring_damping_scale`, поэтому повторное переключение не накапливает множитель и не сбрасывает повреждения колёс.
- Проверка: `veh_zaz968`, OGF spring/damping `2.55/1.25` → `5.10/2.50`; сцепление `0.8428` → `0.4214`. Autotest — `RESULT: PASS`, `errors=0`.
- `CCar::CarBodySurfaceCallback()` не передаёт контакты актёра в `PlayDynamicCollisionSound()`. Поэтому `engine_door`-элементы (`front_door1`/`front_door2` у `veh_paz3206`) больше не проигрывают звук удара, когда игрок их касается; сами элементы остаются физическими и по-прежнему открываются вместе с двигателем.
- Проверка: `veh_zaz968`, актёр поставлен на крышу. До исправления shell оставался активным, `y` колебался в пределах `19.286…19.291`, `vy` — примерно `±0.06`. После исправления shell отключился на `t≈32.5`, `y` стабилен на `19.2904`, актёр остаётся на машине. Autotest — `RESULT: PASS`, `errors=0`.

### Этап 89: стабильная загрузка машин из сохранений

- `CCar::RestoreNetState()` больше не применяет дельта-преобразование по `o_Position/o_Angle` после восстановления `saved_bones`. Серверная ALife-позиция может отставать от физического состояния; на неровной поверхности это сдвигало и поворачивало машину, заталкивало её в геометрию, после чего включение shell давало прыжок или выброс.
- Состояние shell (`CSE_PHSkeleton::flActive`) считывается до `CPHSkeleton::RestoreNetState()` и восстанавливается после загрузки. Раньше `isEnabled()` читался уже после принудительного `Disable()`, поэтому загруженная машина всегда оставалась выключенной и могла прыгнуть позже, когда её включали.
- Восстановление дверей и колёс теперь безопасно, если в сохранении меньше состояний, чем элементов у текущей модели.
- После восстановления `saved_bones` вызывается `PPhysicsShell()->GetGlobalTransformDynamic()` **до** `CalculateBones()`. Метод обновляет `mXFORM` всех элементов из их тел и строит трансформацию shell через `m_object_in_root`. Bone callbacks вычитают именно эту трансформацию, поэтому `CalculateBones()` до её обновления оставлял колёса в bind-позиции; при касании они возвращались на место и могли подбросить машину.
- `CalculateBones()` выполняется два раза. Suspension bone callbacks (`cb_Suspension`) читают трансформации колёсных костей, поэтому первый проход оставляет кости подвески на кадр позади; второй проход ставит их на место сразу после загрузки, не дожидаясь следующего обновления.
- При спавне запоминаются spawn-local трансформации колёс относительно корня машины. После загрузки колёса принудительно возвращаются в эти позиции относительно сохранённого корня и сбрасывают интерполяцию. Это лечит сохранения с уже смещёнными телами колёс: шарниры остаются согласованными, и при первом касании колёса не «прыгают» на место и не подбрасывают машину. Сохранённый ход подвески и угол руля при этом теряются.
- Нельзя заменять это на `PPhysicsShell()->Update()`: он выставляет `mXFORM` из первого элемента без `m_object_in_root`, из-за чего кости колёс снова смещаются относительно кузова.
- Проверка: реальный save/load `veh_zaz968`. Серверная позиция отличалась от shell примерно на `0.82 м` по X/Z; после загрузки машина осталась в shell-позиции `(263.871, 19.304, 550.027)` без смещения, `saved_enabled=1`. После `GetGlobalTransformDynamic()` локальные позиции физических тел колёс и их визуальных костей совпали (`d=0.000`); без него расхождение было разным для каждого колеса. После сброса колёс в spawn-local позиции они симметричны относительно корня (`±0.708`, `±0.626` по X; `1.320`/`-1.082` по Z), и autotest загрузки — `RESULT: PASS`, `errors=0`. Debug-ассерт `CPHElement::Deactivate isActive()` при выгрузке уровня — известный, не связан с загрузкой машины. Обычный autotest — `RESULT: PASS`, `errors=0`.

### Этап 90: загрузка возвратных костей (кабина грузовика)

- Кабина грузовика (`kabina` у `veh_gaz66`, `veh_kamaz` и других) — это не колесо и не `SDoor`, а отдельный элемент, созданный по секции `[kabina]` с `return_force` и записанный в `CCar::return_bones` как `SReturnBone`. Поэтому сброс колёс её не исправлял: после загрузки повреждённого сохранения кабина оставалась смещённой относительно кузова и «прилипала» только при первом касании.
- `SReturnBone` теперь хранит spawn-local трансформацию элемента относительно корня машины (`spawn_local_form`, `spawn_local_valid`), как и `SWheel`.
- `StoreReturnBoneSpawnLocalTransforms()` вызывается в конце `SpawnInitPhysics()` после `StoreWheelSpawnLocalTransforms()`, когда `return_bones` уже заполнен в `ApplyBonePhysicsParams()`.
- `RestoreReturnBoneSpawnLocalTransforms()` вызывается в `RestoreNetState()` сразу после восстановления колёс и до включения/выключения shell. Элемент ставится в spawn-local позицию относительно сохранённого корня, интерполяция сбрасывается, скорости обнуляются.
- Проверка: save/load `veh_gaz66` с принудительно выключенным shell (`flags=4`, `shell=0`). Кабина после загрузки — `active=1 enabled=0 body=(0.000,1.049,2.662) bone=(0.000,1.049,2.662) d=0.000`. Для проверки самого исправления в сохранение был записан намеренно смещённый элемент (`+1.0` по X и Z): без восстановления кабина загружалась в `(1.016,1.072,2.824)`, с восстановлением — обратно в `(0.000,1.049,2.662)`, `d=0.000`. Autotest загрузки — `RESULT: PASS`, `errors=0`.

### Этап 91: общий сброс всех элементов кузова при загрузке

- Отдельные joint-элементы без специального обработчика (например, `kabina` у `veh_zil131`, у которой нет `return_force`) после загрузки повреждённого сохранения оставались смещёнными. Если дверные створки при этом выключены и стоят в bind-позе, они визуально отделялись от смещённой кабины — это и было видно на `veh_zil*`.
- При спавне теперь запоминается spawn-local трансформация **каждого** элемента основного physics shell относительно корня машины (`StoreAllElementSpawnLocalTransforms()`). После восстановления `saved_bones` все активные элементы ставятся в эти позиции относительно сохранённого корня (`RestoreAllElementSpawnLocalTransforms()`), интерполяция сбрасывается, скорости обнуляются. Неактивные элементы (например, закрытые двери, которые `SDoor::Deactivate()` уже выключил) пропускаются: их визуальные кости остаются в bind-позе относительно машины.
- Это покрывает кабины без `return_force`, створки `engine_door` (`veh_paz*`), `headlight_hideaway` и любые другие активные элементы, которые раньше не входили в списки колёс/дверей/возвратных костей.
- После перехода на общий сброс адресные `StoreWheelSpawnLocalTransforms()` / `RestoreWheelSpawnLocalTransforms()` и `StoreReturnBoneSpawnLocalTransforms()` / `RestoreReturnBoneSpawnLocalTransforms()` удалены: их поведение полностью покрывается `StoreAllElementSpawnLocalTransforms()` / `RestoreAllElementSpawnLocalTransforms()`. В `SWheel` и `SReturnBone` больше нет полей `spawn_local_form` / `spawn_local_valid`.
- Проверка: save/load `veh_zil131` и `veh_paz3206` с принудительно выключенным shell (`shell=0`) и намеренно смещёнными элементами. Без общего сброса кабина ZIL загружалась со смещением `d_spawn=0.487`; с общим сбросом расхождений больше `0.01 м` нет ни у одного активного элемента. Створки `front_door1`/`front_door2` у PAZ — `body`/`bone`/`spawn` совпадают, `d_spawn=0.000`. Autotest загрузки — `RESULT: PASS`, `errors=0`.

### Этап 92: створки дверей загружаются в сохранённом положении

- Двери больше не переводятся принудительно в `closed`. `SDoor::RestoreNetState()` восстанавливает сохранённое состояние (`closed`/`opening`/`opened`/`closing`/`broken`), а `RestoreAllElementSpawnLocalTransforms()` пропускает элементы дверей: их трансформация остаётся той, что записана в `saved_bones`. Поэтому открытая дверь загружается открытой, закрытая — закрытой.
- Для `SEngineDoor` после восстановления элементов вызывается `Switch(b_engine_on)`, а `RestoreEngineAndLights()` повторно применяет `SwitchEngineDoors()` после восстановления состояния двигателя. Мотор сразу получает рабочую силу: при выключенном двигателе створки закрываются, при включённом — открываются. `SEngineDoor::Switch()` использует `SetForce()`/`SetVelocity()` вместо `SetForceAndVelocity()`, потому что последний вызывает `PShell->Enable()` и будил машину во время загрузки.
- Сила `engine_door` зависит от состояния двигателя: `StartEngine()`, `StopEngine()` и `Stall()` вызывают `SwitchEngineDoors()`. Дублирующие вызовы из `CarInput.cpp` убраны, поэтому направление силы обновляется и для клавиатуры, и для геймпада, и для скриптового запуска/остановки. Отдельный `Hold()` удалён: он оставлял створки без открывающей/закрывающей силы.
- Кабина и остальные элементы по-прежнему нормализуются общим сбросом; исключение сделано только для элементов `m_doors` и `engine_door`.
- Проверка: сохранение `veh_paz3206` с открытыми дверями. После загрузки `left_door` и `back_right_door` остаются в состоянии `opened` (`state=2`), `update=1`; элементы дверей не пересбрасываются общим сбросом и сохраняют трансформацию из `saved_bones`. Autotest загрузки — `RESULT: PASS`, `errors=0`.

### Этап 93: защита персонажей от выброса в небо контактом с машиной

- Живые персонажи (NPC, мутанты и актёр) не проходят сквозь машину, но и не могут её толкать: основной shell машины после спавна вызывает `DisableCharacterCollision()`, поэтому кузов и колёса игнорируют персонажей.
- Твёрдость обеспечивает отдельный `characters_scraper_shell`: он всегда включён и обновляется, а `CollisionDetectionCallback()` явно пропускает живых персонажей (включая актёра) и не отбрасывает их общим фильтром по `m_pPhysicsShell`. Scraper не связан с машиной шарнирами, поэтому персонаж упирается в него, но не передаёт усилие на динамический shell машины.
- Костные боксы scraper-шелла оставляли щели под днищем и в арках. В `CreateCharacterScraper()` добавлены нижняя плита по `BoundingBox()` и четыре низких боковых юбки (высота `0.7 м` от низа кузова), поэтому мутанты не проходят под машину и через низкие щели между колёсами и кузовом.
- `CollisionDetectionCallback()` и `WheellCollisionCallback()` запоминают задетого живого персонажа, и `CCar::PhDataUpdate()` после шага ограничивает его вертикальную скорость `4 м/с` (актёр пропускается, чтобы не ломать прыжки). Принудительного удержания позы/скорости машины больше нет: машина остаётся активной и двигается от взрывов, других машин, толчков и газа.
- `m_character_contacts` очищается после каждого шага и при `DestroyCharacterScraper()`.
- Проверка: спавн `veh_zaz968` и `m_dog_e` в одной точке. Собака не проходит сквозь машину (scraper регистрирует контакт), при этом машина не удерживается принудительно; загрузка `car_load_test2.scop` — `RESULT: PASS`, `errors=0`. Вручную нужно проверить, что персонаж упирается в машину, но машина свободно реагирует на взрыв/другую машину/газ.

### Этап 94: удар машины по персонажам и объезд машин мутантами

- `CollisionDetectionCallback()` scraper-шелла теперь не только регистрирует контакт, но и вызывает `CCar::HitCharacterFromCar()`. При скорости машины от `2 м/с` персонаж получает синтетический `GE_HIT` (`eHitTypeStrike`): `HitScale = speed - 2`, импульс `mass*HitScale*0.06` с потолком `600`, power `HitScale*0.04` с потолком `0.5` (power в единицах состояния, где `1.0` — полное здоровье; укус собаки — около `0.1`, удар псевдогиганта — около `0.9`), не чаще одного раза в `1000 мс` на персонажа. Актёр пропускается, чтобы не дублировать урон игрока. `SHit.impulse` не доходит до живого NPC/мутанта: у него нет physics shell, а `CPHMovementControl::ApplyHit()` для не-актёра сразу выходит. Поэтому тот же импульс дополнительно применяется напрямую через `CPHMovementControl::ApplyImpulse()` с направлением `y = 0.35`, чтобы машина действительно отбрасывала и поднимала тело. Лёгкое касание при этом не убивает: падение машины на собаку со скоростью `7.6 м/с` дало power `0.2` и impulse `230`, собака осталась жива с `hp=0.776`; при скорости `2.05 м/с` power был `0.0`, impulse `2.2`.
- `CCar::ApplyPush()` перед `applyImpulseTrace()` включает shell, если тот выключен. Раньше удар мутанта по припаркованной/выключенной машине терялся: импульс применялся к спящему телу. Теперь импульс удара мутанта снова раскачивает и толкает машину, но только в ответ на удар; персонажи по-прежнему не могут толкать машину обычным контактом. `rs_car_god` больше не блокирует физическую реакцию: он защищает здоровье машины, но удар мутанта всё равно её раскачивает. Направление толчка берётся по горизонтали от атакующего к машине, а не из анимации: у собаки impulse_dir почти вертикальный и раньше только приподнимал кузов. Момент пересчитывается как `attack_impulse*16 + attacker_mass*4` с потолком `5000`, скорость — с потолком `4 м/с`.
- Точка подхода к машине с актёром теперь выбирается как центр ближайшей боковой грани кузова и фиксируется, пока машина стоит. Раньше она строилась от ближайшей точки поверхности, которая смещалась вслед за монстром, и мутант кружил вокруг машины, лишь случайно попадая в радиус атаки. Пересчёт происходит только при смещении машины больше чем на `2 м` или повороте сильнее примерно `16°`.
- `CMeleeChecker` для врага в машине использует полный радиус атаки `get_max_distance()` вместо `get_min_distance()`. Уровневый граф редко имеет вершину вплотную к кузову, поэтому монстр останавливался в `2–3 м` от машины и не начинал ближний бой; теперь он атакует с достижимой вершины, а `check_hit` проверяет реальную дистанцию до кузова.
- `CControlPathBuilder::move_along_path()` получил локальный объезд машин: если машина находится впереди в пределах `6 м` и её радиус с учётом радиуса мутанта перекрывает курс, желаемая скорость поворачивается в сторону от машины (примерно на `50°`) с замедлением до `0.5` от обычной скорости. Сторона выбирается по текущему положению мутанта относительно центра машины, поэтому он не мечется влево-вправо. Машины выше/ниже более чем на `2.5 м` игнорируются.
- Машина, в которой сидит актёр (`CCar::OwnerActor() != nullptr`), не объезжается: это текущая цель атаки, и существующая car-aware логика ведёт мутанта к её поверхности, после чего срабатывает `check_hit` через кузов.
- `CPHSimpleCharacter::UpdateDynamicDamage()` больше не требует `VERIFY(obj)` для контактов со вспомогательными шеллами без `IPhysicsShellHolder` (у scraper’а `PhysicsRefObject` равен `nullptr`). В Release проверка и раньше была отключена, а в Debug контакт на высокой скорости давал ложный FATAL ERROR.
- Проверка: Debug-сценарий `m_dog_e` за пустым `veh_zaz968` — в отладочном логе фиксировалось срабатывание объезда, собака смещалась в сторону, обходила машину и продолжала движение к актёру; autotest — `RESULT: PASS`, `errors=0`. Сценарий с актёром, посаженным в машину через скрипт (`rs_car_god 1`): собака подошла к борту и нанесла серию ударов; в логе срабатывали `HitEntity -> HitCar`, `HitFromCreature` и `ApplyPush`, машина смещалась и покачивалась (`y` менялся примерно на `0.2 м`, `z` — примерно на `1 м`) даже при включённом god mode. Падение машины на собаку: `HitCharacterFromCar` вызвал `ApplyImpulse` с импульсом `230`, собаку отбросило примерно на `1 м` в сторону и подняло примерно на `0.2 м`; health остался в норме. Спавн машины и собаки в одной точке после null-guard — `RESULT: PASS`, `errors=0`. Загрузка `car_load_test2.scop` — `RESULT: PASS`, `errors=0`.

### Этап 95: враждебность НПС при наезде и атака машины спереди/сзади

- Синтетический хит `CCar::HitCharacterFromCar()` теперь отправляется от имени водителя: при занятой машине `whoID`/`weaponID` берутся из `OwnerActor()->ID()`, а не из ID машины. `CEntityAlive::Hit()` регистрирует драку только для инициатора-`CEntityAlive`; car-объект таким не является, поэтому жертва раньше не получала флаг атаки и не становилась враждебной. Теперь сталкер, которого задавили, получает `ATTACK` в `m_actor_relation_flags` и относится к актёру как к врагу.
- Добавлен `CBaseMonster::ShouldAttackCar()`: если враг — актёр в машине, укусы заблокированы, и расстояние до поверхности кузова меньше `get_max_distance() + 1 м`, монстр принудительно переводится в `eStateAttack`. Вызов вставлен в `CMonsterStateManagerAbstract::update()` до обычного выбора состояния. Это покрывает случаи, когда мутант находится в rest/find-enemy и просто упирается в кузов, потому что обычные условия атаки зависят от дома, отряда и видимости.
- Проверка `car_melee` добавлена не только в `CStateMonsterAttack`, но и в `CStateGroupAttack`: собаки и другие групповые мутанты используют групповой attack-state. При враге в машине и дистанции до кузова меньше `get_max_distance() + 0.5 м` выбирается `eStateAttack_Melee` независимо от того, дошёл ли путь до боковой точки подхода. Это исправляет упор в передний или задний бампер.
- Проверка: собака спавнится в `2 м` перед машиной, актёр садится в неё; в логе `ShouldAttackCar` показывает `dist=0.40` при `max=2.40`, затем срабатывают `HitEntity -> HitCar`, машина получает импульс и покачивается. Временные логи удалены. Autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 96: загрузка створок дверей и пробуждение disabled-машины

- Закрытая дверь после `SDoor::Deactivate()` не имеет bone callback, а `CPHSkeleton::RestoreNetState()` применяет `saved_bones` только к активным элементам. Поэтому створка оставалась в bind/animation-позе и вставала на место только после активации машины. В `CCar::RestoreNetState()` после общего сброса элементов добавлено восстановление визуальной кости неактивных `SDoor`: `LL_GetBoneInstance(bone_id).mTransform = closed_door_form_in_object`. Поза берётся из закрытого положения, вычисленного при `SDoor::Init()`, и остаётся корректной после `CalculateBones()`.
- Машина, сохранённая в покое, загружается с `saved_enabled=0` и выключенным shell. Персонаж, касающийся scraper’а или колеса, теперь вызывает `CCar::WakePhysics()`: если shell активен, но выключен, выполняется `PPhysicsShell()->Enable()`. Это снимает «мёртвое» состояние после загрузки, не возвращая принудительное удержание позы/скорости.
- `WakePhysics()` вызывается из `CollisionDetectionCallback()` и `WheellCollisionCallback()` только при контакте с живым персонажем; контакты scraper’а с собственным кузовом или другими объектами машину не будят.
- Проверка: сохранение `veh_paz3206`/`veh_paz` с `saved_enabled=0`. В Debug-логе после загрузки неактивные `left_door`/`front_door` стоят в закрытой позе, активные `engine_door` — в сохранённой; при постановке актёра вплотную к машине срабатывал `WakePhysics()`. Autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 97: настраиваемый урон тарана без верхнего предела

- Из `CCar::HitCharacterFromCar()` убран верхний предел `Power`: раньше при `HitScale * 0.04 > 0.5` урон обрезался до `0.5`, что достигалось уже примерно на `14.5 м/с`. Теперь `Power = HitScale * 0.04 * ram_damage_factor`, поэтому быстрая машина может убить персонажа с одного удара.
- В `[m_car_base]` (`configs/misc/vehicles.ltx`) добавлен `ram_damage_factor = 1.0` (допустимый диапазон `0..10`). Параметр читается в `CCar::LoadParams()` через `READ_IF_EXISTS` и масштабирует только урон здоровью; импульс отбрасывания `min(mass * HitScale * 0.06, 600)` не меняется.
- Проверка: `veh_zaz968` падает с высоты `120 м` на `m_dog_e`; при `ram_damage_factor = 1.0` здоровье собаки упало до `0.269–0.324` (урон `0.68–0.73`, выше прежнего потолка `0.5`), при `0.5` — примерно вдвое меньше. Autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 98: удержание закрытых дверей и проходимость низа машины

- Одиночная запись `LL_GetBoneInstance(bone_id).mTransform = closed_door_form_in_object` в `CCar::RestoreNetState()` не сохранялась: `CKinematics::CalculateBones()` на следующем кадре пересобирает кость из bind-трансформа. Поэтому закрытая створка снова могла отрисоваться отдельно от машины до активации двери. Теперь `SDoor::Deactivate()` устанавливает `bctCustom` callback `SDoor::ClosedBoneCallback`, который каждый кадр возвращает кость в `closed_door_form_in_object`. Callback снимается в `net_Destroy()` перед очисткой `m_doors`; при открытии двери `CPHElement::Activate()` заменяет его на физический.
- `CCar::CreateCharacterScraper()` запоминает helper-геометрии нижней плиты и боковых юбок. В `CollisionDetectionCallback()` контакты актёра именно с этими геомами игнорируются (`do_colide = false`): невидимая плита больше не отталкивает игрока от кузова. Для NPC и мутантов helper-геометрии остаются твёрдыми, поэтому низ машины по-прежнему закрыт от подлезания.
- Проверка: закрытые `left_door`/`back_right_door` автобуса удерживаются в закрытой позе после загрузки; при временном смещении callback на `+0.5 м` позиция сохранялась все кадры, а без callback возвращалась к bind. Актёр, поставленный вплотную к борту, не отбрасывается невидимой юбкой. Autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 99: сохранение открытых дверей и толкание машины sprint+F

- Двери при загрузке сохраняют состояние: обычные открытые `SDoor` остаются открытыми, закрытые — закрытыми. Моторы `engine_door` не запускаются на первом кадре; `RestoreEngineAndLights()` больше не вызывает `SwitchEngineDoors()` на загрузке, поэтому мотор не дёргает створки после появления машины. Открытая створка не закрывается после первого касания, а закрытая не открывается сама.
- Для загруженной машины положение engine-дверей определяется сохранённым состоянием двигателя (`SEngineDoor::ApplyEngineDoorState()`): выключен — открытый предел петли, включён — закрытый. Поза строится из bind-трансформа вокруг оси и якоря петли, а не из сохранённой мировой позиции. После установки сразу вызывается `Switch(!engine_on)` и усиленный `Hold()`, поэтому мотор удерживает створку с первого кадра, не дожидаясь первого запуска/остановки двигателя.
- Одна створка может крепиться к другой: `BuildLocalTarget()` сначала строит позу родительской створки, затем переводит дочернюю в её пространство, поэтому вторая створка не остаётся висеть отдельно.
- `SEngineDoor::Switch()` теперь сам выбирает знак скорости по разнице между текущим углом и целевым пределом, а не по сырому знаку `velocity` из конфига. Раньше для этих петель знак был противоположным, из-за чего первый запуск/остановка двигателя не двигали створку и требовался повторный цикл.
- Сохранённая позиция обычной открытой створки также может быть смещена от петли. Для открытых `SDoor` ориентация берётся из сохранённой матрицы, а элемент пересобирается вокруг bind-петли (`SDoor::RebuildFromSavedOrientation()`).
- Для новых машин (`flSavedData == false`) `SwitchEngineDoors()` по-прежнему вызывается после создания: при выключенном двигателе створки открываются, при включённом — закрываются.
- Добавлено толкание машины: `sprint + F` по машине вызывает `CCar::PushByActor()` вместо входа. Импульс фиксированный: `750` единиц, без масштабирования по массе. Импульс прикладывается в точке попадания луча (`rq_result.range` от камеры) и в направлении взгляда игрока, поэтому удар по двери, крылу или колесу даёт соответствующий момент. Множитель `push_impulse_factor` (`0..10`, по умолчанию `1.0`) добавлен в `[m_car_base]` в `vehicles.ltx`.
- Проверка: engine-двери закрываются при включённом двигателе и открываются при выключенном. В сохранении с двойной створкой `front_door2` строится в пространстве `front_door1`: после загрузки обе створки находятся у кузова (`255.78` и `255.46` по X при центре машины `254.43`), а не висят в воздухе. Autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 100: проходимость вокруг машин

- Нижняя плита и боковые юбки scraper’а больше не строятся из визуального `BoundingBox()`: он включал открытые двери и пустые углы, из-за чего невидимая коллизия выступала далеко за кузов. Границы helper-боксов теперь считаются как объединение реальных bone-box’ов машины (`ExtendBounds()`), поэтому коллизия повторяет форму кузова.
- Контакты helper-геометрий игнорируются не только для актёра, но и для всех людей/NPC (`cast_base_monster() == nullptr`). Мутанты по-прежнему упираются в нижнюю плиту и не могут заползти под машину; видимые bone-box’ы кузова остаются твёрдыми для всех.
- Проверка: autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`; загрузка `car_load_test2`, `bus_test`, `bus_closed_test` и спавн машины/собаки проходят.

### Этап 101: выход из машины с удержанием sprint

- `CCar::detach_Actor()` проверяет удержание sprint (`Shift` или gamepad-кнопка `kSPRINT_TOGGLE`). При обычном выходе вызывается `PressBreaks()` и машина остаётся на стояночном тормозе; при выходе с зажатым sprint вызывается `ReleaseBreaks()`, поэтому машина не встаёт на тормоза и может продолжать катиться.

### Этап 102: коллизия створок с персонажами

- Bone-box’ы дверей исключены из статического `characters_scraper_shell`: их коллизия оставалась в bind-позе и не следовала за открытой створкой.
- Для каждой двери создаётся отдельный кинематический shell с одним box’ом (`m_door_scrapers`), который каждый кадр ставится по текущей bone-трансформации двери и следует за родительской/дочерней створкой. Поэтому игрок и NPC сталкиваются с дверьми в любом положении, включая открытые engine-двери.
- Shell’ы зарегистрированы в той же collision-группе, что и кузов, чтобы не толкать саму машину, и удаляются вместе с остальным scraper’ом.

### Этап 103: точная коллизия кузова и створок

- Статический `characters_scraper_shell` строился из визуальных bone-box’ов (`LL_GetBox`/`obb`) и включал кости без физической формы (например, `exhausts`). Их крупные визуальные box’ы создавали невидимую стену сбоку машины. Теперь scraper собирается из тех же `SBoneShape`, что и реальный физический shell машины; кости с `stNone`/`sfNoPhysics` пропускаются. Игрок и NPC снова сталкиваются с кузовом, но уже по реальным формам коллизии.
- Нижняя плита и боковые юбки остаются helper-геометриями только для мутантов: контакты людей с `m_scraper_underbody_geoms` по-прежнему отбрасываются.
- Дверные follower-shell’ы строятся по физическому box’у створки (`SBoneShape::box`), а не по визуальному OBB. Пока дверь закрыта и её элемент деактивирован, follower держит створку твёрдой; при активном элементе follower отключается, чтобы не дублировать реальную коллизию.
- Проверка: autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`; загрузка `car_load_test2`, `bus_test`, `bus_closed_test`, спавн машины/собаки и спавн `veh_zaz968`/`veh_paz3206` вплотную к актёру проходят.

### Этап 104: коррекция проникновения машины при загрузке

- Сохранённая поза машины может быть слегка в земле или стене: серверное состояние и `saved_bones` фиксируют положение на момент сохранения, а разрешения проникновения при загрузке не было. Старый LA-код использовал `CPHActivationShape`, но в IXRAY этот класс не экспортируется; `ResolveLoadPenetration()` использует экспортируемый `ActivateShapePhysShellHolder`.
- Box для проверки строится по активным элементам физического shell, а не по визуальному `BoundingBox()`: визуальный box включает деактивированные двери и может опускаться ниже колёс. Неактивные элементы и элементы без body пропускаются.
- На время работы activation shape отключается коллизия основного shell, scraper’а и дверных follower’ов, затем их прежнее состояние восстанавливается. Само смещение применяется к shell через `TransformPosition()`, после чего `XFORM()` и `mXFORM` элементов обновляются через `GetGlobalTransformDynamic()`.
- Отрицательное смещение по Y отбрасывается: если машина загружена в воздухе, activation shape не должен уронить её вниз. Положительное смещение по Y и горизонтальная коррекция убирают проникновение в землю/стену.
- Проверка: `car_load_test2`, `bus_test`, `bus_closed_test` — коррекция `0.03–0.12 м` по Y, autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`.

### Этап 105: баланс тарана и тестовый выключатель helper-геометрий

- Минимальная скорость тарана поднята до `10 км/ч` (`10 / 3.6 ≈ 2.78 м/с`). Ниже этой скорости машина не наносит урон персонажу и только толкает его.
- Урон тарана удвоен: `Power = HitScale * 0.08 * ram_damage_factor` вместо `0.04`. Импульс отбрасывания не изменён.
- Максимальное значение `ram_damage_factor` в конфиге поднято с `10` до `100` (clamp в `CCar::LoadHandlingAndCameraDefinitions()`).
- `rs_car_scraper_helpers` остаётся временным переключателем: по умолчанию `0` (плита и юбки не сталкиваются). Команда регистрируется только при `!MASTER_GOLD`, то есть недоступна в Release; значение по умолчанию там всё равно `false`.
- Проверка: autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`; загрузка `car_load_test2`, `bus_test`, `bus_closed_test` и спавн машины/собаки проходят.

### Этап 106: новый режим character-коллизий и legacy-переключатель

- Старый режим с `DisableCharacterCollision()` на основном shell удалён. Основной shell всегда сохраняет character-коллизии, а `CarBodySurfaceCallback()` в обычном режиме отклоняет их до solver’а. Scraper при этом блокирует персонажей и наносит урон тарана.
- Проверка character-контакта перенесена до раннего выхода для колёс, поэтому новый режим работает и для колёсных элементов, а не только для кузова.
- `ActorObstacleCallback()` не позволяет material-флагу `flActorObstacle` повторно включить отклонённый character-контакт.
- Добавлен переключатель `rs_car_legacy_character_push`: `0` — новый режим (по умолчанию), `1` — legacy, где мутанты и НПС снова толкают машину через основной shell. В legacy scraper игнорирует character-класс, а урон тарана сообщается из `CarBodySurfaceCallback()`.
- `rs_car_scraper_helpers` остаётся отдельным тестовым переключателем helper-геометрий.
- Проверка: autotest Debug/RelWithDebInfo/Release — `RESULT: PASS`, `errors=0`; загрузка `car_load_test2`, спавн машины и собак у колёс в обоих режимах.

### Этап 107: полный откат character-коллизий

- Откатаны `2aca5e5223` и `e1fad7d26d`, а также последующие правки character-коллизий (`59551784e5`, `3cebd25e16`, `678c9ed1c4`). Осталась только прежняя legacy-схема: персонажи сталкиваются с основным shell машины и могут толкать её, scraper остаётся отдельным кинематическим shell’ом для ragdoll’ов и персонажей.
- Удалены `m_legacy_character_push`, `rs_car_legacy_character_push`, `rs_car_scraper_helpers`, `m_scraper_underbody_geoms`, дверные follower-shell’ы, `m_character_contacts`, `m_character_hit_times`, `RegisterCharacterContact()`, `ClampCharacterContacts()`, `WakePhysics()`, `HitCharacterFromCar()` и `ApplyCharacterCollisionMode()`.
- `CollisionDetectionCallback()`, `CarBodySurfaceCallback()` и `ActorObstacleCallback()` возвращены к поведению до `2aca5e5223`; `WheellCollisionCallback()` больше не регистрирует character-контакты. Возвращены прежние параметры `HitFromCreature()`/`ApplyPush()` из `e1fad7d26d`.
- Из AI мутантов убраны изменения `e1fad7d26d`: поиск машины как цели, обход/атака машины и регистрация удара водителя. `PHSimpleCharacterInline.h` также возвращён к состоянию до `e1fad7d26d`.
- Удалён добавленный для нового режима API `EnableCharacterCollision()`/`SetCharacterClassCollide()`.
- Сохранены не связанные с character-коллизиями изменения: двери и их коллизионные box’ы (`80d7213ac0`), `ResolveLoadPenetration()`, `PushByActor()` и отключение стояночного тормоза при выходе на sprint (`2cb815d622`).
- Параметр `ram_damage_factor` удалён: его единственным потребителем был `HitCharacterFromCar()`, поэтому после отката он только читался из конфига и ни на что не влиял. Урон персонажам от машины снова считается через `ph_crash_speed_min`/`ph_crash_speed_max` и `ph_collision_damage_factor`.

### Этап 108: настраиваемый порог скорости тарана

- Жёсткая проверка `SafeCarCollisionSpeed = 5 км/ч` удалена из `CPHMovementControl::UpdateCollisionDamage()`; порог больше не привязан к мутантам и не обнуляет урон до расчёта.
- `CCar` отдаёт порог через `GetRamDamageMinSpeed()`; в `CPhysicsShellHolder` по умолчанию возвращается `0`.
- `CPHMovementControl::UpdateCollisionDamage()` сам определяет машину по инициатору урона: для занятой машины — через `CActor::GetCarObject()`, иначе — через `cast_physics_shell_holder()` инициатора. Если порог задан и скорость машины ниже него, `fContactSpeed` обнуляется до расчёта урона. Это работает и для прямых контактов с кузовом, и для контактов через scraper/скрытое тело водителя, и для мутантов, и для НПС.
- `ram_damage_min_speed` читается в `CCar::LoadHandlingAndCameraDefinitions()` из секции машины (`[m_car_base]` или конкретная модель в `vehicles.ltx`). Единицы — км/ч. Если ключ отсутствует, значение остаётся `0`, то есть дополнительного порога нет и работает прежний legacy-путь. Пример: `ram_damage_min_speed = 5` — ниже `5 км/ч` урон не начисляется.
- `ph_crash_speed_min`/`ph_crash_speed_max` остаются порогами контактной скорости персонажа, а не скорости автомобиля; они по-прежнему применяются после проверки `ram_damage_min_speed`.
- Проверка: сборка Debug/RelWithDebInfo/Release; autotest-загрузка `car_load_test2` и спавн машины с собакой/кровососом — без регрессий.

### Этап 109: новый режим тарана и толкания мутантов

- Коммит `08e201a72d`: на основной physics-shell машины добавлен `CCar::CarRamCallback()`. Для живого `CBaseMonster` он запоминает контакт в `CPHMovementControl::SetCarContact()` и на `ram_contact_memory` мс включает режим внешнего толкания.
- В `CPHMovementControl` добавлены `SCarContact`, `ApplyCarContact()` и флаг `m_external_push`; `CMovementManager::move_along_path()` каждый кадр ограничивает нормальную скорость мутанта и сохраняет касательную составляющую пути.
- В `CPHSimpleCharacter` режим отключает обычное управление ускорением/торможением, не даёт персонажу заснуть и поднимает лимит скорости до `100 м/с`; актёр исключён из режима.
- Новые ключи машины: `ram_push_scale` (`1.5`), `ram_max_push_speed` (`25 м/с`), `ram_contact_memory` (`150 мс`), `ram_min_speed` (`1 м/с`), `ram_separation_bias` (`3 м/с`), `ram_mutant_push_speed` (`0.5 м/с`). Ключ `ram_damage_min_speed` остаётся отдельным порогом урона в км/ч.
- Важно: `CarRamCallback()` **не наносит урон**, а только толкает мутанта; `ram_damage_min_speed` не отключает это толкание. Медленная машина может сдвинуть/подбросить мутанта, и смерть затем придёт от падения. Толкание реализовано только для мутантов; НПС и актёр получают только legacy collision damage.
- Найденные риски: `m_external_push` сбрасывается только из `UpdateCarContact()` при обновлении movement manager (у мутанта нет аварийного сброса, как у актёра); `CB3Character` не реализует `SetExternalPush()`, поэтому на Box3D поведение иное; скорость контакта берётся у корневого элемента shell, а не у конкретного элемента; контакт обрабатывается только на основном shell, не на scraper.
- Проверка: Debug/Release собираются; autotest загрузки и спавна проходит. Отдельного автотеста на `CarRamCallback`, залипание внешнего толкания и Box3D нет.

### Этап 110: псевдогигант и вампир кровососа

- Коммит `5addab76b1` объединяет `0ef0c1585a` (Pseudo gigant car impulse) и `5f33578da4` (Car bloodsucker vampire fix).
- Для псевдогиганта добавлен `CCar::ApplyGigantKick()` и ключ `gigant_kick_impulse` в кг·м/с. `-1` сохраняет legacy-импульс `20 * масса машины`, `0` отключает реакцию, положительное значение задаёт фиксированный импульс (clamp `0..200000`). Удар намеренно игнорирует `rs_car_god`.
- Для кровососа вампирская атака не запускается, если актёр находится в машине (`CActor::IsInCar()`); обычные melee-атаки по машине остаются.
- Найденные замечания: `ApplyGigantKick()` не применяет импульс к неактивному shell; для не-машин в `pseudo_gigant.cpp` сохранено прежнее обращение к `obj->m_pPhysicsShell` без проверки на `nullptr`; проверка `IsInCar()` продублирована в двух заголовках bloodsucker, что безвредно, но избыточно.
- Подробная таблица параметров, поведение по типам целей и полный список рисков: `docs/engine/transport-cars-collision.md`.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` и спавна машины с собакой/кровососом — `RESULT: PASS`.

### Этап 111: скольжение мутантов при толкании машины, часть 1

- Коммит `833126684d`: `CCar::CarRamCallback()` получил определение колёсного контакта (`WheellCollisionCallback`), выбор ближайшей локальной грани `BoundingBox()` машины, `slide_axis`, `outward_axis` и `side_bias`. Ось slide идёт вдоль грани, наружная ось — от той же грани; для колёсного контакта позиция берётся из `cphc.GetPosition()`.
- `SlideSpeed` берётся из `MonsterMovement::eVelocityParameterRunNormal`; в `SetCarContact()` добавлены `slide_scale`, `slide_speed`, `side_bias`, `body_contact` и параметры устойчивости направления.
- Контакт корпуса считается приоритетным 150 мс: колёсные контакты обновляют `outward_axis`, но не заменяют ось slide корпуса, пока приоритет не истечёт. Для смены грани используется 250-мс hysteresis.
- `ApplyCarContact()` получил второй параметр `desired_speed`; `CMovementManager::move_along_path()` передаёт его в обоих ветках. Внутри добавлены:
  - определение ухода от машины по взгляду/path/текущей скорости и `StartCarLeave()`, который отключает `m_external_push` на 300 мс;
  - выбор стороны slide по взгляду, path-скорости или текущей скорости;
  - удержание стороны через `slide_lock`, `slide_flip` и `slide_confirm`;
  - память направления после потери контакта (`slide_memory`);
  - сглаживание касательной скорости (`Device.fTimeDelta * 12`).
- На этом этапе временно появились глобальные console-переменные `ph_mutant_car_slide_*`, `ph_mutant_car_friction` и обнуление трения car-контакта в `CPHSimpleCharacter::InitContact()`.
- Новые ключи машины: `ram_mutant_slide_scale`, `ram_mutant_slide_lock`, `ram_mutant_slide_flip`, `ram_mutant_slide_confirm`, `ram_mutant_slide_memory`. Значения по умолчанию: `1.0`, `400`, `0.5`, `150`, `600`.
- Риски этапа: `SlideSpeed` из скорости бега может двигать стоящего мутанта; ось строится по визуальному AABB, а не по collision shell; состояние body/wheel и памяти направления глобально для movement controller, а не привязано к машине.

### Этап 112: стабилизация slide и watchdog external push

- Коммит `85ba872427` объединяет `d8d3d9839a` (fix 1) и `7ee969d444` (fix 2); в ветке оставлен один коммит.
- `CPHMovementControl::ValidateCarContact()` вызывается из `CCreature::UpdateCL()` каждый клиентский апдейт. Если контакт истёк, а `move_along_path()`/`UpdateCarContact()` были пропущены, watchdog сбрасывает `m_external_push`.
- Уход от машины подтверждается мягче: `CarLeaveStrongDot = 0.35`, `CarLeaveConfirmMs = 150` и `m_car_leave_facing_time`. Явный взгляд наружу отпускает сразу, слабый — только после подтверждения или реального отделения; это убирает мигание между slide и leave.
- Параметры `slide_lock`, `slide_flip`, `slide_confirm`, `slide_memory` перенесены из глобальных console-переменных в секцию машины. Временные команды `ph_mutant_car_slide_*` и `ph_mutant_car_friction` удалены.
- Удалены `ph_mutant_car_friction` из `PhysicsCommon.h`, специальное обнуление трения car-контакта в `CPHSimpleCharacter::InitContact()` и `cphc.SetFriction(0.f)` из `CarRamCallback()`. Сейчас при `m_external_push` трение car-контакта обычное; slide держится на `ApplyCarContact()` и `StartCarLeave()`.
- Риски: стоящий/атакующий мутант может получить форсированный slide из-за `contact.slide_speed`; ось slide может расходиться с collision shell; `CarRamCallback()` по-прежнему только на основном shell, не на scraper; Box3D не реализует `SetExternalPush()`. Трение car-контакта и перенос состояния на другую машину по результатам обсуждения проблемой не считаются.
- Подробная таблица параметров, разбор поведения и полный список рисков: `docs/engine/transport-cars-collision.md`.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`. Отдельного автотеста на slide, `StartCarLeave`, `ValidateCarContact`, Box3D и смену машины в пределах `ram_mutant_slide_memory` нет.

### Этап 113: удалён StartCarLeave

- Полностью удалена leave-система: `StartCarLeave()`, `m_car_leave_until`, `m_car_leave_facing_time`, `CarLeaveGraceMs`, `CarLeaveOutwardDot`, `CarLeaveStrongDot`, `CarLeaveConfirmMs`, `CarLeaveSeparationDot`, блок `wants_to_leave` и условное отключение `m_external_push` по leave.
- `m_external_push` теперь включён на всё время car contact. Снимается только при истечении контакта в `UpdateCarContact()` или watchdog’ом `ValidateCarContact()`.
- Уход от машины обеспечивается path-скоростью, которую `ApplyCarContact()` возвращает в movement manager. Отдельное отключение контакта для ухода не используется.
- Таран со спины мутанта больше не выключает external push, поэтому AI не получает обратно обычное ускорение и не может остановить машину.
- Следствие: AI path вдоль борта снова может давать движение вдоль машины, пока контакт активен. Если это нежелательно, подавлять нужно касательную составляющую path, а не отключать car contact.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`.

### Этап 114: толкание с места

- Текущий коммит: `CarRamCallback()` определяет намерение машины двигаться при нулевой скорости. Условие: `b_engine_on`, `e_state_drive == CCar::drive`, нажата тяга (`fwp || bkp`), а направление передачи (`XFORM().k`, для `CurrentTransmission() == 0` — назад) совпадает с направлением на мутанта (`dot > 0.1`).
- В контакт добавлен `start_push_speed`; новый ключ машины `ram_start_push_speed` (по умолчанию `0.5 м/с`, диапазон `0..5`). При старте с места он даёт начальный наружный толчок, пока `car_normal` не превысил `ram_min_speed`.
- Толчок масштабируется `ram_push_scale` и ограничивается `ram_max_push_speed`; `ram_min_speed` остаётся порогом уже движущейся машины.
- `has_intent` и подавление касательной для AI path не добавлялись в этом этапе; `has_intent` добавлен в этапе 115.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`.

### Этап 115: persistent tangent и has_intent

- `ApplyCarContact()` больше не стартует касательную от измеренной `current_tangent` каждый кадр. Добавлен `m_car_slide_tangent`, который сохраняется между кадрами и плавно ведётся к `target_tangent`; при смене стороны, контакта или истечении контакта сбрасывается. Если измеренная касательная больше накопленной, она подтягивает `m_car_slide_tangent` вверх, но не выше `target_tangent`.
- Это убирает эффект «упёрся в машину»: при лобовом ударе касательная теперь накапливается, а не гасится физикой каждый кадр. Раньше при `current_tangent ≈ 0` и `Device.fTimeDelta * 12 ≈ 0.037` за кадр добавлялось около `0.2 м/с`, и трение снова обнуляло скорость.
- Перед принудительным slide добавлен `has_intent`: `desired_speed > 0.05`, `path_normal < -0.01`, `car_pushes` или `|current_tangent_speed| > 0.05`. Стоящий/атакующий мутант у припаркованной машины не скользит.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`.

### Этап 116: has_intent из откатанного коммита и удаление debug

- `has_intent` перенесён в начало `ApplyCarContact()` — до обновления `m_car_slide_speed` и fallback на `contact.slide_speed`, как в откатанном `b36f7101a9`. Старая отдельная проверка `no_speed` удалена как избыточная.
- Временный `ph_car_contact_debug`, лог `[car-slide]` и Debug-оверлей удалены после тестов. На поведение slide это не влияет.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`.

### Этап 117: min slide speed и ограничение от скорости машины

- `SCarContact::slide_speed` заменён на `min_slide_speed` — нижнюю границу базовой скорости slide до применения `ram_mutant_slide_scale`.
- `CarRamCallback()` заполняет её:
  - `CBaseMonster` — `Velocity_RunFwdNormal.velocity.linear`;
  - `CAI_Stalker` — `free_stand_run_forward` из его `movement_speeds` через `stalker_movement_manager_base::free_run_speed()`.
- `ApplyCarContact()`: `effective_min_slide_speed = min(min_slide_speed, car_velocity.magnitude() * 0.5)`, затем `slide_speed = max(desired_speed/m_car_slide_speed, effective_min_slide_speed)`, и только после этого `target_tangent = max(|path_tangent|, slide_speed * slide_scale)`. `desired_speed` и `path_tangent` не ограничиваются скоростью машины.
- `ram_mutant_slide_scale` остаётся общим для мутантов и NPC; `ram_min_speed` не меняется (`0.1`), потому что он также управляет `ram_separation_bias` для нормального push.
- Проверка: Debug/Release собираются; autotest загрузки `car_load_test2` — `RESULT: PASS`, `errors=0`.

### Этап 118: точка контакта, кэш геометрии и телеметрия slide

- `CarRamCallback()` выбирает грань по реальной точке контакта `cphc.GetPosition()` и для корпуса, и для колеса. `Other->Position()` больше не используется: у крупных мутантов центр тела может быть дальше от грани, чем точка касания.
- Геометрия машины кэшируется в `CCar::PrepareSlideGeometry()`: локальный `BoundingBox()`, его центр/полуразмеры, обратная матрица и горизонтальные оси `X/Z`. Кэш обновляется один раз за физический шаг по `physics_world()->StepsNum()`, поэтому контактные callback-и не инвертируют матрицу и не пересчитывают box на каждый контакт.
- `SCarContactParams` заменил многопараметрический `SetCarContact()`. `slide_axis` проецируется на плоскость контакта и нормализуется один раз при записи контакта; `ApplyCarContact()` только проверяет ось и не повторяет проекцию.
- `SCarContactTelemetry`, `GetCarContactTelemetry()` и `DumpCarContact()` дают периодический лог `[car-slide]` (интервал 250 мс) при включённом `rs_car_slide_info`. Строка содержит имя/ID машины (`veh`), признак того, что за рулём актёр (`player`), тип контакта, нормаль, ось, скорость машины, минимум slide, side bias, текущий tangent, выбранное направление и остаток памяти контакта. Лог общий для всех машин; `veh`/`player` позволяют отфильтровать нужную.
- `ValidateCarContact()` уже содержит early-out для свежего контакта; `m_character->GetVelocity()` оставлен, потому что вызов идёт раз в кадр на контакт и не является узким местом.
- Проверка: Debug/Release/RelWithDebInfo собираются; телеметрия проверена вручную на `[car-slide]`.

### Этап 119: collision-геометрия и приоритет контактов

- `CPHContact::GetGeometryBox()` отдаёт OBB контактного collision-геома (`CODEGeom::get_Box`) для ODE и Box3D. ODE ищет `CODEGeom` по фактическому contact geom, потому что `bone_id` в user data может быть выставлен позже `CODEGeom::init()`.
- `CCar::PrepareSlideGeomBox()` кэширует OBB, обратную матрицу и полуразмеры отдельно для каждого `CODEGeom` на один `physics_world()->StepsNum()`. `CarRamCallback()` использует этот OBB для `DX/DZ`, `side_bias`, `slide_axis` и `near_end`; визуальный `BoundingBox()` остаётся fallback'ом.
- `SetCarContact()` получил приоритет в пределах одного физического шага: body важнее wheel, более глубокий body-контакт важнее, при близкой глубине предпочитается контакт с родительской collision-костью, иначе сохраняется текущая грань. Порог смены грани поднят до `0.85`, lock — до 500 мс.
- Телеметрия `[car-slide]` дополнена `geom=<bone_id>`, `edge=<0|1>`, `depth=<м>` и `parent=<0|1>`.
- Stall escape для вогнутых карманов добавлен в этапе 120.
- Проверка: Debug/Release/RelWithDebInfo собираются; в логе проверены `geom`, `depth`, `parent`.

### Этап 120: stall escape для кромок и карманов

- `ApplyCarContact()` отслеживает фактическое смещение существа вдоль `slide`. Если `|tangent| > 0.2 м/с`, а реальная скорость меньше `0.1 м/с` в течение 300 мс, включается outward-импульс: `contact.normal * 1.5 м/с` на 200 мс.
- Состояние сбрасывается при потере контакта, новом контакте и смене направления slide. Это покрывает зацепление за кромку бампера, колесо и другие вогнутые карманы.
- Телеметрия дополнена `esc=<0|1>` и `stall=<с>`.
- Проверка: Debug/Release/RelWithDebInfo собираются.

### Этап 121: stall по cside и корректный near_end

- Stall теперь считается по `cside` — `side_bias`, канонизированной по выбранному `dir`. Это убирает скачок `+1.6 ↔ -1.6`, когда на одном углу попеременно приходят контакты колеса и кузова с противоположными осями.
- Добавлена мёртвая зона `0.08 м`: малое изменение `cside` не сбрасывает таймер, поэтому скачок между wheel/body-контактами не мешает накопить 300 мс.
- `near_end`/`edge` теперь проверяет только координату вдоль slide: `|DZ|` для боковой грани и `|DX|` для передней/задней. Раньше `edge=1` было почти всегда, потому что вторая координата контакта всегда лежит на границе box.
- В телеметрию добавлена `cside`.
- Проверка: Debug/Release/RelWithDebInfo собираются.

### Этап 122: удержание body-грани при конфликте с колесом

- `CarBodyContactAuthorityMs` увеличено с 150 до 500 мс. Пока body-контакт свежий, wheel-контакт только продлевает жизнь контакта и даёт normal push, но не меняет `axis/dir`. Это стабилизирует длинную собаку, которая одновременно касается борта и заднего колеса.
- Новый импульс по колесу не добавлялся: направление и точка касания колеса не дают достаточной информации, чтобы безопасно толкать всю капсулу в многоточечном клине. Существующий stall escape остаётся и при выбранной body-грани использует нормаль борта, то есть направление от машины.
- Проверка: Debug/Release/RelWithDebInfo собираются.

### Этап 123: окно stall для медленной ходьбы

- `CarSlideStallTime` увеличено с 0.3 до 0.6 с. При deadband `0.08 м` порог прогресса снизился с ~0.27 до ~0.13 м/с, поэтому медленная ходьба вдоль борта больше не запускает stall escape.
- Настоящее застревание на колесе/кромке (`~0.01 м/с`) и фронтальный угол по-прежнему достигают порога и получают `esc`.
- Проверка: Debug/Release/RelWithDebInfo собираются.

### Этап 124: сохранение компрессии подвески при загрузке

- `CPHSkeleton::SaveNetState()` строит `min/max` для q8-квантования только по активным элементам. Раньше деактивированные закрытые двери возвращали `(0,0,0)` и растягивали диапазон до расстояния от начала координат: для машины на `x=-338` шаг q8 достигал `1.33 м`, поэтому колёса после загрузки уезжали примерно на метр в сторону. Неактивные состояния теперь клампятся в валидный диапазон и сохраняются с `enabled=false`.
- `CCar::RestoreNetState()` проверяет сохранённый диапазон `saved_bones`. Если он больше 25 м по любой оси, сейв считается старым/повреждённым: колёса не берутся из него и сбрасываются в spawn-local позу. Тело такого старого сейва всё ещё может стоять в q8-смещённой позиции; после загрузки его нужно перезаписать.
- `CCar::RestoreAllElementSpawnLocalTransforms()` больше не возвращает колёсные элементы в spawn-local позу. `saved_bones` уже содержит position/quaternion колёс, включая ход подвески и угол руля. Колёсный элемент сохраняется, если его локальная позиция относительно сохранённого корня отличается от spawn не больше чем на `WheelLoadMaxSpawnDrift` (0.75 м); иначе используется прежний spawn-local fallback.
- `CCar::RestoreNetState()` запоминает, применил ли `CPHSkeleton::RestoreNetState()` полный набор `saved_bones`. Если набор применился и все активные колёса прошли проверку, `ResolveLoadPenetration()` не вызывается: сохранённая поза уже содержит высоту контакта, а общий AABB activation box на неровной поверхности поднимал машину выше сохранённой. Для неполных/повреждённых сейвов и сброшенных колёс коррекция остаётся fallback.
- Двери, кабина и остальные элементы по-прежнему обрабатываются как раньше; `SWheelState` и формат сейва не менялись.
- Проверка: на реальном сейве воспроизведён уход колёс примерно на 1 м из-за q8-диапазона ~338 м; после исправления новый сейв `veh_zaz968` имеет диапазон ~3.4×2.2×4.4 м, а после загрузки дрейф колёс относительно spawn составляет 0.17–0.26 м — это сохранённая компрессия подвески, а не сдвиг в сторону. Autotest загрузки — `RESULT: PASS`, `errors=0`.

### Этап 125: возврат engine-створок после загрузки

- `SEngineDoor::ApplyEngineDoorState()` после установки створки в целевое положение вызывает `Switch(!engine_on, true)`. Раньше `Switch()` при `Delta ≈ 0` выставлял нулевую скорость: мотор только удерживал створку силой, поэтому после удара она не возвращалась в открытое/закрытое положение.
- Для положения «уже в пределе» направление скорости теперь берётся из порядка `opened_angle`/`closed_angle`, а не из нулевой разницы. Мотор продолжает давить в целевой предел и возвращает створку после внешнего воздействия.
- Убрано дополнительное `force * 5` при загрузке: створка использует штатную `joint_force` из конфига, поэтому не становится чрезмерно тугой. `Hold()` по-прежнему используется только как временное удержание до восстановления.
- Проверка: `veh_paz3206` (две створки, одна в пространстве другой), save/load. После загрузки обе створки активны, `engine=0`, `ForceMotion=1`, текущий угол совпадает с целевым, скорость мотора `±4`; autotest загрузки — `RESULT: PASS`, `errors=0`.

### Этап 126: управление гироскопией колёс

- Гироскопический режим и множитель инерции колёс проверены и удалены: на руление они не влияют. Вместе с ними удалены флаг `dxBodyNoGyro`, API `dBodySetGyroscopicMode`/`dBodyGetGyroscopicMode` и команды `rs_car_gyroscopic_mode`/`rs_car_wheel_spin_inertia`.
- Параметр `gyroscopic_mode` удалён из конфигов машин. Папки `backup`/`backup2` не изменялись.
- Проверка: RelWithDebInfo собран; нужен тест на `ph_frequency 50` и высокой скорости.

### Этап 127: first-person водитель, руки и анимации

- Добавлены опции `driver_first_person_animations`, `driver_car_animation`, `hide_driver_first_person` и `hide_driver_head_arms_first_person`.
- Для машины можно подключить отдельный OMF водителя: он добавляется к набору анимаций актёра, поддерживаются новый и старый наборы, включая face-partition idle головы. Для SoC добавлен отдельный вариант анимации.
- Видимая first-person модель водителя фиксируется в idle; при входе она остаётся скрытой, пока не устоялась анимация машины.
- `hide_driver_head_arms_first_person` скрывает голову и руки от плеч, оставляя шею и плечи, чтобы закрыть проёмы торса; вместо HUD-рук используются руки first-person модели водителя. Видимость переприменяется при смене камеры, `OnChangeVisual()` и восстанавливается при выходе.
- В R4/DS0 скрытые кости сохраняют трансформ, поэтому голова и руки схлопываются в текущей позиции шеи/ключицы, а не в начало координат или сиденье.
- Руки водителя получили per-finger углы grip/air, общий кадр поворота кисти, зеркалирование twist-оси относительно колеса и инерцию regrip. HUD-руки скрываются за рулём; `rs_car_steer_factor` остаётся отладочной командой.
- Добавлена анимация переключения передач рукой: правая рука по умолчанию, `driver_hands_gear_left_hand` выбирает левую, `driver_hands_gear_auto` ограничивает путь передачами forward ↔ reverse. Рука держится `gear_delay`, рычаг также ждёт `gear_delay`; ручные переключения проходят через нейтральный центр, forward ↔ reverse идёт через обычную стадию переключения. Для кисти можно задать третий угол (gear), offset, elbow pole, скорость, дугу и дополнительное удержание.
- Проверка: требуется визуальный прогон first-person камеры, входа/выхода, смены визуала, руления и переключения передач на машинах с OMF водителя.

### Этап 128: handbrake, drift и устойчивость звука

- Handbrake выставляет нулевую цель мотора на тормозных колёсах, но `Drive()` записывал поверх неё обычную цель привода. Из-за этого при газе с зажатым handbrake задние колёса дёргались до следующего физического шага. Теперь цель привода пропускается для тормозных колёс, а флаг handbrake сбрасывается до восстановления привода.
- `slip_sliding` измерял угол бокового скольжения кузова, который ненулевой в любом повороте. Теперь используется боковая скорость неповоротных колёс, нормированная горизонтальной скоростью; для четырёхрулевых машин сохранён fallback по кузову.
- Инициализация звука машины и задержка старта проверяются; расчёты engine/whine/blower защищены от нулевых делителей и нефинитных значений. Whine не работает на стоящей машине и не сохраняет NaN-состояние. Звук сигнала уничтожается вместе с остальными звуками машины, дублирующие stop/stall-пути объединены, неиспользуемые поля удалены.
- Проверка: требуется ручной прогон handbrake + газ, занос и звук на холостом ходу/в движении.

### Этап 129: slip-факторы колёс в воздухе

- Обновление тяги колеса теперь выполняется всегда для активных колёс, включая длительные полёты.
- Пока колесо без контакта, его friction slip-факторы плавно приближаются к тем же значениям, что у колеса, катящегося медленнее машины. Это подготовка к приземлению.
- Подготовка выполняется только при включённом теле колеса: у выключенной (спящей) машины контакты тоже не приходят, но она припаркована, а не летит. После касания обычная логика slip/восстановления берёт управление на себя.
- Проверка: требуется прыжок/отрыв колёс и приземление на разных поверхностях.

### Этап 130: примятая трава от колёс

- В коллизионном callback каждого колеса запоминается средняя точка контакта с землёй.
- Из последних контактов строится один ориентированный footprint: наклонная машина не приминает траву рядом с собой, а машина в воздухе не оставляет следов.
- Fallback по визуальному footprint используется только для припаркованной машины с выключенным physics shell и землёй близко под ней.
- Сохранены обновление по скорости и мгновенное примятие; полностью примятые элементы пропускаются, лишние квадратные корни в проходе меток убраны. Удалён устаревший `RemoveGrassSpheres`; документация `docs/engine/detail-layers-editor.md` обновлена.
- Проверка: требуется проезд по траве, наклонная машина и машина в воздухе.

### Этап 131: отсутствующие кости дверей

- `BI_NONE` для двери или багажника больше не попадает в `m_doors`: отсутствующая кость логируется и пропускается.
- Невалидные двери пропускаются при выборе ближайшей двери выхода.
- Инициализация двери, world position, exit position и проверки front/area защищены от невалидных костей, отсутствующей кинематики и отсутствующих bone data.
- Исправляет падение при выходе из трактора, где `trunk_bone = back_bamper` отсутствует в визуале.
- Проверка: сценарий выхода из машины с отсутствующей костью багажника.

### Этап 132: следы колёс на малой скорости

- `tire_trail_similars` из секции машины теперь передаётся через `add_StaticWallmark` в wallmark-движок вместо жёсткого порога `0.02`; дефолт для машин — `0.01`.
- При похожем маркере новый запрос отбрасывается, а существующий след остаётся. Раньше маркер заменялся каждый физический кадр и следовал за пятном контакта, поэтому след начинался только после разгона.
- Первый маркер остаётся на месте даже при буксовании; новые добавляются по мере движения через `simil`. Остальные static wallmarks (пули, кровь, ножи) по-прежнему используют `0.02` и замену.
- Проверка: в игре на `veh_gaz24` — при буксовании на месте первый след остаётся, при медленном движении след появляется без разгона до 5 км/ч.

### Этап 133: атака мутантов по машине без AOM

- `can_attack_on_move()` уже отключал AOM для врага в машине, но `TranslateActionToPathParams()` продолжал включать путь для `ACT_ATTACK` по сырому `aom_enabled`. Мутант бежал с анимацией атаки и кружил вокруг кузова. Теперь используется `can_attack_on_move()`, и в ближнем бою с машиной путь выключается.
- Для врага в машине дистанция ближнего боя считается по ближайшей точке OBB кузова (`GetEnemyAttackPosition`), а не по лучу в корень машины: косой луч давал `2.8 м` при фактических `1.7 м`, из-за чего `can_start_melee()` не срабатывал.
- Порог входа в melee для машины уменьшен на `0.5 м` относительно `MinAttackDist`, чтобы атака начиналась внутри досягаемости анимации; выход из melee остаётся по `MaxAttackDist`.
- Отдельно исправлено залипание у car-aware вершины. Кровосос мог стоять в `eStateAttack_Run` на расстоянии `1.94 м` от кузова: `MinAttackDist - 0.5 = 1.5 м`, а граф-вершина ближе не даёт, поэтому путь считался завершённым. Теперь melee начинается, когда мутант в пределах `1 м` от car-aware вершины подхода; удар с `1.94 м` проходит, потому что попадает в `params.dist = 2.5 м`.
- Для car-подхода задан `path().set_distance_to_end(0.f)`: иначе стандартный радиус прибытия `1 м` останавливал мутанта на метр раньше и без перехода в melee.
- Только для врага в машине по событию конца анимации атака перезапускается, пока текущее действие остаётся `ACT_ATTACK`. Если состояние уже перешло в `Run`, следующий `update()` выбирает бег. Это убирает зависание на последнем кадре атаки или в анимации разворота. Для обычных, не-машинных целей ветка анимаций оставлена прежней. Принудительный `force_noloop` не используется: проверка показала, что перезапуска по концу анимации достаточно, а вмешательство в цикличность модели не требуется.
- Проверка: с car-перезапуском и без `force_noloop` кровососы стабильны; при отключении перезапуска проблема с залипанием атаки возвращается. Поэтому `force_noloop` удалён, а перезапуск оставлен.
- `check_hit()` для машины проверяет дистанцию до ближайшей точки кузова и не отбрасывает валидный удар из-за трассировки, которая упирается в рельеф или вспомогательную коллизию машины раньше кузова; при контакте точка удара берётся по корпусу.
- Проверка: `test8`, кровососы у машины. Временный лог показывал `canAOM=0`, переход из `eStateAttack_Run` в `eStateAttack_Melee` и повторяющиеся `[carhit] hit=1` на дистанциях `0.6–2.0 м` при `params.dist = 2.5 м`; autotest загрузки — `RESULT: PASS`, `errors=0`.
- Для ручной проверки добавлена команда `ai_dbg_car 1|0` (Debug/RelWithDebInfo, в Release отсутствует). Раз в секунду она пишет в лог строку `[car-ai]` для мутантов в радиусе `40 м` от актёра: цель, `actorInCar`, `biteBlocked`, `cfgAOM`, `canAOM`, состояние, действие, текущая анимация, флаг attack-состояния, скорость, дистанция до кузова, tracking-вершина, цель пути, состояние path builder, текущий blend и готовность к melee. При включённом флаге также пишется `[carhit]` с результатом проверки удара.

### Этап 134: множитель урона Burer по машине

- В `[m_car_base]` (`configs/misc/vehicles.ltx`) рядом с `burer_gravi_impulse_factor` добавлен `burer_gravi_damage_factor` (по умолчанию `1.0`, диапазон `0..100`). Он наследуется всеми машинами и может быть переопределён в секции конкретной модели.
- `CBurer::HitGraviCar()` передаёт в `CCar::HitFrom()` значение `Gravi_Hit_Power * burer_gravi_damage_factor`. Дальше урон, как и раньше, умножается на `strike_immunity` машины. Множитель не влияет на толчок: для него остаётся отдельный `burer_gravi_impulse_factor`.
- Проверка: при `burer_gravi_damage_factor = 1.0` поведение прежнее; `0` полностью отключает урон от грави-волны, оставляя толчок; значения больше `1` усиливают только урон.

### Этап 135: точка и направление импульса gravi-волны Burer по машине

- `CBurer::UpdateGraviObject()` сохраняет направление движения волны до трассировки к центру врага. Раньше `dir` перезаписывался направлением на цель, а толчок считался от центра машины к позиции волны, поэтому удар всегда был центральным.
- Прямое попадание по машине врага: точка удара — ближайшая точка OBB кузова к центру волны; при попадании через `RayPick` — фактическая точка пересечения луча с кузовом (`new_pos + dir * range`).
- Для машин, попавших в сферу волны через `q_sphere`, точка удара — ближайшая точка OBB кузова к центру волны.
- `PushGraviCar()` принимает мировую точку контакта и направление волны, переводит точку в локальное пространство машины и вызывает `applyImpulseTrace`. Внецентренный удар даёт рыскание и крен, а не только поступательный толчок. Формула скорости по массе и `burer_gravi_impulse_factor` не изменилась.
- Одна машина по-прежнему получает не более одного толчка за волну; урон наносится отдельным событием `HitFrom`.
- Проверка: после сборки — волна в угол кузова разворачивает машину, волна в центр двигает её поступательно; `test8` с Burer и машиной.

### Этап 136: подсказки взаимодействия с машиной

- Пока актёр сидит в машине, подсказки действий с машиной не показываются: дверь, багажник и используемые кости больше не выводят «Открыть дверь»/«Использовать» из салона.
- На пешем ходу при наведении на кузов (не дверь, не багажник и не используемая кость) показывается новая подсказка `car_push`: «Толкнуть (SHIFT+Use)». Она соответствует существующему действию Sprint+Use, которое применяет `CCar::PushByActor()`.
- Толчок и его подсказка ограничены `1 м` (`CarPushDistance`): в `CActor::UpdateCL()` подсказка появляется только при `RQ.range <= 1`, а в `CActor::ActorUse()` толчок при большем расстоянии не выполняется.
- Строка `car_push` добавлена во все четыре игровых пакета — `gamedata`, `gamedata_coc`, `gamedata_cs`, `gamedata_soc` — и во все доступные в них языки: cze/cz, eng, fra, ger, hg, ita, pol, rus, spa.
- Проверка: в машине подсказки нет; на пешем ходу наведение на дверь показывает «Открыть дверь», на багажник — «Открыть багажник», на кузов — «Толкнуть (SHIFT+F)»; с расстояния больше `1 м` подсказки нет и толчок не срабатывает.

### Этап 137: здоровье колёс в car info

- `CCar::DrawCarInfo()` (`rs_car_info`) выводит для каждого активного колеса строку `health: <current> / <max>`.
- Если `max_health = 0` (конфиг считает деталь неуязвимой), выводится `0.00 / 0.00 (indestructible)`.
- Для доступа к значению `CDamagableHealthItem` получил публичные `GetHealth()` и `GetMaxHealth()`.
- Механика: здоровье колеса задаётся в `[damage_items]` модели; `0` — неуязвимое. У колеса два уровня повреждения: при 50% и ниже ослабляется пружина и усиливается демпфирование, при 0 дополнительно перекашивается ось hinge2 и включаются частицы; отдельного отрыва колеса нет. Ремонт возвращает здоровье, пружину, демпфирование и ось.

### Этап 138: вылет при ремонте повреждённых колёс

- `TParticlesPlayer::StopParticles()` и `AutoStopParticles()` теперь ищут точную кость, а при её отсутствии — ближайшую родительскую, как это уже делал `StartParticles()`. Раньше колесо запускало частицы через `get_nearest_bone_info()`, а при ремонте `StopParticles()` искал точную кость, не находил её и вызывал `SBoneInfo::StopParticles()` через `nullptr`.
- `VERIFY(bi)` в RelWithDebInfo отключён, поэтому проверка не спасала. Добавлены рабочие проверки `bi` и `ps`; `StartParticles()` также не разыменовывает несозданный particle object.
- Причина вылета: в `[particle_bones]` машины перечислены `root` и `front_bamper`, а не кости колёс. При `max_health = 0` колёса не получали уровней повреждения и `StopWheel1/2` не вызывались; после включения здоровья колесо сломалось, запустило частицы, а ремонт вызвал остановку через несуществующую кость.
- Проверка: `rs_car_repair` после повреждения колёс с ненулевым `[damage_items]` не должен падать; частицы колеса останавливаются на ближайшей родительской кости.

### Этап 139: партикл повреждённого колеса

- `CCarDamageParticles::PlayWheel1/2` теперь вызывают `TParticlesPlayer::StartParticlesOneShot()` и запускают эффект из точной кости колеса, а не из ближайшей кости `[particle_bones]`. Если кости колеса нет в списке, `StartParticlesOneShot()` добавляет её в `TParticlesPlayer` с нулевым offset.
- Для циклических эффектов источник работает `2 секунды` (`LoopedOneShotBurstMs`), затем замолкает, уже созданные частицы доигрывают и объект удаляется. Нециклические эффекты играют один раз естественно.
- `StopWheel1/2` при ремонте используют ту же кость колеса, поэтому останавливают именно его частицы.
- Проверка: при повреждении колеса партикл появляется у колеса и не крутится бесконечно; после ремонта частицы останавливаются.

### Этап 140: отключена поломка оси колеса

- `CCar::SWheel::ApplyDamage(2)` больше не перекашивает ось `hinge2` через `dJointSetHinge2Axis2()`. Раньше это сильно дестабилизировало машину и выглядело как её поломка.
- Партикл `wheels_damage_particles2` второго уровня сохранён.
- Поле `default_axis2` и его восстановление при ремонте удалены, потому что ось больше не меняется.
- Проверка: после повреждения колёс машина не начинает вести себя как сломанная по оси.

### Этап 141: дебафы колёс — только сцепление на нуле

- `CCar::SWheel::ApplyDamage(1/2)` больше не меняет пружину и демпфирование подвески. Остались только партиклы повреждения.
- Добавлен `SWheel::IsBroken()`: `max_health > 0` и текущее здоровье `<= 0`. Неуязвимые колёса с `max_health = 0` не считаются сломанными.
- В `applywheelCollisionParams()` для сломанного колеса коэффициенты трения контакта `sp.mu` и `sp.mu2` умножаются на `BrokenWheelGripFactor = 0.5`, то есть сцепление уменьшается вдвое.
- Пока здоровье больше нуля, включая половину здоровья, негативных эффектов нет: уровень 1 только запускает партикл.
- `Repair()` теперь только останавливает партиклы; сброс пружины/демпфирования не нужен, потому что повреждение их больше не меняет.
- Проверка: при здоровье 50% поведение машины не меняется; при нуле у этого колеса сцепление вдвое ниже, остальные колёса работают как обычно.

### Этап 142: радиус коллизии колеса при нулевом здоровье

- В `wheels_params` и в секции конкретной кости добавлен ключ `broken_radius_factor` (по умолчанию `1.0`, диапазон `0.1..1.0`). Он задаёт множитель радиуса физической коллизии колеса при нулевом здоровье.
- `SWheel` хранит исходный `collision_radius` геометрии и `collision_element`; логический `SWheel::radius` намеренно не меняется.
- `CPhysicsElement::SetCollisionRadius()` — новый виртуальный метод с пустой реализацией по умолчанию. В ODE `CPHElement` перебирает цилиндрические геометрии и вызывает `CCylinderGeom::set_radius()`; Box3D пока не реализует изменение радиуса.
- `SWheel::UpdateCollisionRadius()` применяет `collision_radius * broken_radius_factor` при `IsBroken()` и возвращает исходный радиус при ремонте. Вызывается из `ApplyDamage()`, `Repair()` и `RestoreNetState()`.
- Проверка: при `broken_radius_factor = 0.75` и нулевом здоровье радиус коллизии колеса уменьшается до 75%; после ремонта возвращается; save/load сохраняет состояние.

### Этап 143: люфт оси сломанного колеса

- При нулевом здоровье нерулевое колесо получает свободный ход боковой оси в пределах `1°` в каждую сторону (рулевым колёсам люфт не выдаётся — см. этап 157). Здоровое колесо остаётся жёстким: ось по-прежнему перпендикулярна оси поворота без люфта.
- В `wheels_params` и в секции конкретной кости добавлен ключ `broken_axis_play` (в градусах, по умолчанию `1.0`, диапазон `0..10`). Неуязвимые колёса (`max_health = 0`) люфта не получают, потому что `IsBroken()` для них ложно.
- В ODE у `dxJointHinge2` появилось поле `play` и функция `dJointSetHinge2AxisPlay()`. Пока `play = 0`, ряд перпендикулярности работает как раньше — жёсткое равенство. При `play > 0` внутри полосы `±play` ряд фиксируется в ноль (импульс не прикладывается), а на границах превращается в односторонний упор, поэтому ось может качаться, но не может уйти за `±1°`.
- Ряд перпендикулярности перестаёт быть неограниченным при `play > 0` (`info->nub` уменьшается на 1), иначе решатель LCP игнорировал бы границы упора.
- Ось упора берётся из текущих осей hinge2 (`Axis1 × Axis2`), поэтому люфт нерулевого колеса идёт вокруг его собственной оси вращения, а не вокруг фиксированной мировой.
- `CCar::StabilizeWheelAxes()` для сломанного нерулевого колеса оставляет наклон внутри полосы и корректирует только превышение, чтобы пост-шаговая проекция не убирала люфт. Здоровое колесо корректируется полностью, как раньше; у рулевого колеса полосы нет, поэтому оно корректируется всегда (см. этап 157).
- `SWheel::UpdateAxisPlay()` вызывается из `ApplyDamage()`, `Repair()`, `RestoreNetState()` и `Init()`; ремонт и загрузка здорового состояния возвращают `play = 0`.
- В `rs_car_info` добавлена строка `steering_axis_play`.
- Проверка: здоровое колесо жёсткое; при нуле здоровья нерулевое колесо качается не больше чем на `1°` вбок; после ремонта люфт исчезает; save/load сохраняет состояние; рулевое колесо люфта не получает и поворачивается как целое.

### Этап 144: звуки сломанного колеса

- `tire_sound_damaged` — дополнительный loop-звук сломанного колеса. Он играет одновременно с обычным поверхностным `tire_sound_*`, а не вместо него, и использует ту же громкость и частоту, что и обычный loop.
- `tire_sound_pop` — одноразовый звук, который проигрывается в момент, когда колесо впервые становится полностью сломанным. Повторные попадания по уже сломанному колесу звук не повторяют; после ремонта и повторной поломки хлопок звучит снова.
- Оба ключа читаются из секции машины в `vehicles.ltx` внутри общего переключателя `tire_sounds`. Дефолты: `car\wheel_damaged` для damaged loop и `car\wheel_pop` для хлопка; пустое значение отключает соответствующий звук.
- `tire_sounds` в движке по умолчанию выключен: без явного `tire_sounds = true` в секции машины колёсные звуки, включая новые, не загружаются и не играют.
- Неуязвимые колёса (`max_health = 0`) хлопок не получают, потому что никогда не считаются сломанными.
- Загрузка сохранения с уже сломанным колесом хлопок не проигрывает: состояние восстанавливается через `SetHealth`/`RestoreEffect`, а не через `Hit`.
- Проверка: с заданными ключами сломанное колесо шумит поверх обычного loop и один раз хлопает при поломке; без ключей — тишина, обычные `tire_sound_*` работают как раньше; ремонт убирает damaged loop.

### Этап 145: направление партиклов колеса и цвета здоровья в `rs_car_info`

- Партиклы `wheels_damage_particles1/2` при поломке колеса теперь запускаются с развёрнутым на 180° базисом (`0, -1, 0`), поэтому летят вверх от колеса, а не в землю.
- В `rs_car_info` строка здоровья машины и строка здоровья каждого колеса окрашиваются по стадии повреждения: жёлтый — первая стадия, красный — вторая и выше. У колёс две стадии, у машины три, поэтому красным у машины считаются вторая и третья стадии. Цвет целого состояния остался прежним: зелёный у колеса, белый у машины; после ремонта цвет возвращается.
- Проверка: партиклы видны над колесом; цвет здоровья меняется при переходе через порог стадии и сбрасывается после ремонта.

### Этап 146: направление партиклов по колесу и инвентарь перевёрнутого багажника

- Партиклы повреждения колеса больше не используют фиксированное мировое направление `0, -1, 0` из этапа 145. Направление выводится из текущей ориентации колеса: локальная ось «вверх» берётся из обратного bind-преобразования кости, затем переводится текущим телом колеса с учётом подвески, поворота и вращения. Поэтому эффект поворачивается вместе с колесом и не зависит от того, как стоит машина. Знак по-прежнему инвертируется, потому что эффекты соавторены в противоположную сторону.
- Багажник перевёрнутой машины: крышка открывается в землю и не доходит до `opened_angle`, поэтому состояние навсегда остаётся `opening`, а инвентарь открывался только из `opened`/`broken`. Теперь `CCar::Use` считает `opening` достаточным для открытия инвентаря: после первого нажатия крышка открывается, после второго открывается инвентарь.
- Проверка: сломать колесо и провернуть его — направление партиклов вращается вместе с колесом при любом положении машины; перевернуть машину, открыть багажник и повторно нажать «использовать» — инвентарь открывается.

### Этап 147: люфт сломанного колеса только при контакте

- `broken_axis_play` теперь активен только при контакте колеса с поверхностью. `SWheel::GetAxisPlay()` возвращает ноль, если колесо не сломано, если у него нет контакта (`collision_params.traction`) или если колесо рулевое (см. этап 157). Флаг сбрасывается через 50 мс после последнего контакта, поэтому при отрыве колеса люфт исчезает с небольшим запозданием, а при посадке возвращается.
- `CCar::StabilizeWheelAxes()` больше не корректирует ориентацию колеса, у которого люфт активен: полосу `±play` держит односторонний упор hinge2. Для здорового колеса и для колеса в воздухе (люфт выключен) пост-шаговая проекция работает как раньше.
- Причина: в воздухе свободная ось превращалась в гироскопический шарнир, рулевой и приводной моторы через наклонённую ось обменивались моментом, а позиционная правка кватерниона без правки угловой скорости давала рывки. При контакте люфт остаётся и по-прежнему ограничен `±play`.
- Проверка: сломать нерулевое колесо на земле — люфт есть; поднять машину — примерно через 50 мс люфт пропадает, колесо не уводит в сторону, не раскручивается само и не дёргается; опустить — люфт возвращается. Здоровое и рулевое колесо ведут себя как раньше, save/load сохраняет состояние.

### Этап 148: вращение партиклов вместе с колесом и надёжная остановка

- Направление партиклов повреждения колеса теперь пересчитывается каждый кадр. Этап 146 задавал его только при спавне: `StartParticlesOneShot()` запоминал базис в `SParticlesInfo::angles`, а `UpdateParticles()` каждый кадр брал те же углы и менял только позицию. В итоге источник всегда рождал частицы в одном мировом направлении. Теперь у записи есть режим `follow_bone`: при спавне направление переводится в систему координат кости, а в `UpdateParticles()` каждый кадр умножается на текущую матрицу кости (`XFORM() * LL_GetBoneInstance(index).mTransform`) и из него заново строится базис. Поэтому при раскрутке колеса новые частицы вылетают вперёд-вверх-назад-вниз, а не в фиксированную сторону. Уже вылетевшие частицы сохраняют свою скорость.
- Остановка колёсного эффекта стала неотложенной. `SBoneInfo::StopParticles(sender_id, false)` вызывал `ps->Stop()` с аргументом по умолчанию `bDefferedStop = true`: источник глушился, но объект оставался «играющим», пока не доживут все частицы. Для зацикленного `vehiclefx\exhaust_1` это выглядело как «эффект не перестал играть», особенно после ремонта. Теперь используется `Stop(false)`: источник глушится, счётчик частиц обнуляется, `IsPlaying()` становится false, и `UpdateParticles()` уничтожает объект. Отложенный дедлайн при этом снимается, чтобы старая задержка не сработала на переиспользованном объекте. Косметический дым машины (`Stop1/2/3`) по-прежнему гаснет отложенно.
- `TParticlesPlayer::StopParticles(sender_id, ...)` ищет ровно ту кость, к которой был привязан one-shot, без подъёма к родителю. Раньше `get_bone_info_or_nearest()` мог уйти к `root` и не остановить колесо (или задеть чужие партиклы на корне).
- `SWheel::RestoreNetState()` при синхронизации менее повреждённого состояния теперь не только добавляет недостающие стадии через `RestoreEffect()`, но и гасит эффекты более повреждённых стадий (`StopWheel1/2`) и обновляет `m_level_applied`. Раньше восстановление здорового колеса оставляло старый loop.
- `SWheel::ApplyDamage()` получил защиту `if (level == m_level_applied) return;`. Без неё повторный прямой вызов перезапускал one-shot и сдвигал дедлайн остановки вперёд, из-за чего эффект мог жить бесконечно.
- Проверка: сломать колесо и раскрутить его — направление вылета новых частиц вращается вместе с колесом (вперёд-вверх-назад-вниз); отремонтировать колесо — эффект пропадает сразу на всех колёсах, включая правое заднее; повторный удар по уже сломанному колесу не перезапускает таймер; save/load и синхронизация состояния не оставляют висящих эффектов.

### Этап 149: виртуальный радиус колеса при поломке

- `broken_radius_factor` теперь уменьшает не только радиус физической коллизии, но и логический `SWheel::radius` (отменяет решение этапа 142, где он намеренно не менялся). От `radius` зависят оценка скорости по угловой скорости колеса, размер следа шины (`WheelMargin`), пробы воды и параметры эффектов, поэтому сдутое колесо уменьшается согласованно во всех подсистемах, а после ремонта или синхронизации состояния возвращается к исходному размеру.
- Базовый радиус берётся из сохранённого `collision_radius` (радиус геометрии на момент `Init()`), а не из `getRadius()`: после `SetCollisionRadius()` последний вернул бы уже уменьшенное значение, и повторное применение множителя накапливалось бы.
- `SWheel::UpdateCollisionRadius()` переименован в `SWheel::UpdateWheelSize()`: он применяет `broken_radius_factor` к обоим радиусам и возвращает исходные значения при ремонте и синхронизации состояния.
- Проверка: при `broken_radius_factor = 0.75` и нулевом здоровье уменьшаются и коллизия, и виртуальный радиус (след шины и водяные эффекты меньше, оценка скорости по колесу ниже); после ремонта оба радиуса возвращаются; save/load сохраняет состояние.

### Этап 150: глобальная остановка зацикленных one-shot эффектов

- Причина, по которой колёсные партиклы продолжали играть после выхода из машины: эффект запускается как зацикленный one-shot и должен замолкать по таймеру. Таймер проверялся только в `TParticlesPlayer::UpdateParticles()`, а он вызывается из `CPhysicsShellHolder::UpdateCL()`. Когда машина уходит в disabled (`processing_deactivate`), `CObjectList::SingleUpdate()` перестаёт вызывать `UpdateCL()`, поэтому отложенная остановка не срабатывала до пробуждения машины.
- Дедлайн остановки переехал на сам партикл-объект: `CParticlesObject::StopAfter(ms)` запоминает абсолютное время, а `CParticlesObject::Update()` вызывается глобальным обновлением частиц (`CGamePersistent::UpdateParticles()`) независимо от `UpdateCL()`. По истечении срока он делает `Stop(true)`: источник замолкает, а уже вылетевшие частицы спокойно догорают. `CancelStopAfter()` снимает отложенную остановку при явной остановке эффекта.
- Поле `SParticlesInfo::stop_time` и его обработка в `UpdateParticles()` удалены как излишние: теперь дедлайн живёт вместе с партикл-объектом и переживает деактивацию владельца.
- Остальные правки этапа 148 сохранены: точный поиск кости при остановке, `Stop(false)` при ремонте и синхронизации, сброс стадий в `RestoreNetState()` и защита `ApplyDamage()` от повторного запуска. Они закрывают отдельные случаи (ремонт, net sync, повторный урон), а не деактивацию машины.
- Проверка: сломать колесо, выйти из машины (она уходит в disabled) — эффект замолкает примерно через 2 секунды и частицы догорают; вернуться в машину — эффект не возобновляется; сломать колесо и сразу отремонтировать — эффект гаснет сразу; save/load не оставляет висящих эффектов.

### Этап 151: надёжность повреждений и звуков машины

- Урон колесу теперь приходит через общий путь повреждения деталей машины. Раньше обработчик колеса перекрывал базовый, но не участвовал в общем вызове: урон, отправленный через общую ссылку на деталь, обходил колесо, и звук разрыва шины мог не проиграться. Теперь попадание в колесо всегда доходит до его обработчика, а звук разрыва играет один раз в момент перехода в полностью сломанное состояние и не повторяется на уже сломанном или неуязвимом колесе.
- Взрыв машины глушит все её зацикленные звуки: оба шинных цикла (обычный и повреждённый), двигатель и выхлоп. Перед уничтожением звуковой части сбрасывается состояние двигателя, иначе обновление звука снова включало бы приводной цикл уже после очистки. Удаление машины также освобождает повреждённый шинный цикл, а не только обычный.
- Обновление колёсных партиклов и запуск разового эффекта больше не падают, если у владельца уже нет визуала или скелета, а запрошенной кости нет в модели: эффект остаётся с фиксированным направлением и использует смещение без привязки к кости. Номер кости проверяется по числу костей скелета. Это закрывает падения при удалении машины и при несовпадении кости из конфига.
- Отложенная остановка разового эффекта снимается при явной остановке. Раньше старый срок мог остаться на переиспользованном партикл-объекте и оборвать новый эффект раньше времени.
- Калибровка привода и тормозов считается от несломанного радиуса колеса, зафиксированного при инициализации, а не от текущего, который уменьшается при поломке. Инициализация колеса теперь сразу публикует итоговый радиус тем же путём, что и поломка с ремонтом. Поэтому поломка колеса больше не меняет передаточное отношение привода и коэффициент торможения, а нулевой `reference_radius` в конфиге не даёт деления на ноль.
- Проверка: попадание в колесо даёт один звук разрыва; взрыв машины прекращает двигатель, оба шинных цикла и выхлоп, и они не возобновляются; удаление машины и отсутствующая в модели кость не роняют игру; после поломки колеса передаточные числа и торможение остаются прежними; повторный запуск эффекта после остановки не обрывается старым сроком.

### Этап 152: защита обычного запуска партиклов и параметров радиуса

- Обычный запуск партиклов (не только разовый колёсный эффект) больше не падает, если у объекта уже нет владельца, визуала или скелета, а запрошенной кости нет в модели. Раньше эти пути разыменовывали владельца и скелет без проверки, хотя при удалении объекта компонент партиклов может пережить своего владельца. Теперь при отсутствии владельца эффект просто не запускается, а отсутствующая кость не ищется по цепочке родителей.
- Множитель логического радиуса колеса ограничен рабочим диапазоном, а нечисловое значение сбрасывается к единице. Ноль или отрицательное значение в конфиге больше не обнуляет радиус, от которого считаются скорость по колесу, след шины и эффекты; множитель радиуса сломанного колеса дополнительно остаётся в пределах от 0.1 до 1, как и раньше.
- Калибровка тормозного момента хранит исходные значения из конфига отдельно от уже отмасштабированных. Повторная инициализация колеса (например, после пересоздания физического тела) пересчитывает момент от конфига, а не умножает прошлый результат ещё раз, поэтому торможение не растёт от повторного запуска.
- Проверка: удаление объекта с активными партиклами и кость, отсутствующая в модели, не роняют игру; `radius_factor = 0`, отрицательное или мусорное значение не ломает скорость, след и эффекты; повторная инициализация колеса не усиливает торможение.

### Этап 153: вторая ось люфта у сломанного нерулевого колеса

- Сломанное нерулевое колесо теперь люфтит по обеим осям, перпендикулярным вращению, а не по одной. Вращение вокруг собственной оси остаётся свободным, к нему добавляется люфт вокруг оси поворота: колесо может немного подруливать в обе стороны, как разболтанный шкворень. Раньше у нерулевого колеса эта ось была жёстко зажата, поэтому люфт был только в одной плоскости.
- Величина люфта берётся из того же `broken_axis_play` (в градусах), что и раньше, и действует только пока колесо полностью сломано и касается поверхности. В воздухе люфт по-прежнему пропадает, чтобы колесо не начинало свободно вращаться вокруг оси поворота. Нечисловое значение в конфиге сбрасывается к безопасному, а само значение ограничено рабочим диапазоном.
- Исходные пределы оси поворота запоминаются при инициализации колеса. При поломке они расширяются на величину люфта, при ремонте, потере контакта и синхронизации состояния возвращаются к исходным. Пока люфт открыт, привод на этой оси отключается: мотор на оси поворота нерулевому колесу не назначается кодом машины, он может достаться от трения в скелете модели, и с раскрытыми пределами он гасил бы качание. Рулевые колёса не затронуты: их осью управляет рулевой привод со своими ограничениями, и сам люфт им не выдаётся (см. этап 157).
- Проверка: сломать заднее (нерулевое) колесо — оно крутится и одновременно качается в двух направлениях; рулевое колесо ведёт себя как раньше; поднять машину — люфт исчезает; отремонтировать или загрузить сохранение — колесо снова жёсткое, пределы оси поворота восстановлены.

### Этап 154: отключение рулевых бустов при пробитом колесе

- `steer_speed_boost` и `steer_spin_boost` больше не работают, если хотя бы одно колесо машины полностью сломано. Оба буста добавляют дополнительную скорость поворота от руления и рассчитаны на то, что все шины держат дорогу; с пробитым колесом они давали неестественно резкий доворот.
- Состояние проверяется по всем колёсам машины: достаточно одного полностью сломанного. Повреждённое, но не пробитое колесо бусты не отключает. После ремонта колеса бусты снова начинают работать сами, без перезапуска машины или перезагрузки.
- В отладочном выводе `steer_boost` и `spin_boost` показываются как `0`, пока бусты отключены, чтобы HUD не показывал несуществующее усиление.
- Проверка: на скорости войти в поворот с `steer_speed_boost` — машина получает дополнительный доворот; пробить любое колесо — доворот пропадает, обычное руление сохраняется; отремонтировать — доворот возвращается. То же для `steer_spin_boost` в заносе и на малой скорости.

### Этап 155: снятие усилия с заблокированной двери

- Если обычная дверь не смогла полностью открыться за три секунды, усилие открытия с неё снимается: мотор перестаёт давить на препятствие, дверь удерживается слабым статическим моментом в достигнутом положении и считается открытой. Раньше дверь, упёршаяся в стену, другую дверь или актёра, продолжала давить на препятствие бесконечно и будила физику каждый шаг.
- Отсчёт начинается в момент запуска открытия — из закрытого или из закрывающегося состояния — и перезапускается, когда дверь открывают повторно, в том числе командой выхода из машины. Обычное открытие без препятствий укладывается в доли секунды, поэтому таймаут не срабатывает.
- После снятия усилия дверь ведёт себя как открытая: её можно закрыть повторным использованием, через неё можно выйти, а повторный выход не заставляет её снова давить в препятствие. Двери с пружиной (`spring_loaded`) не затрагиваются: их доводит пружина, а не мотор открытия.
- Проверка: прижать дверь к стене или другой машине и открыть — примерно через 3 секунды она перестаёт давить и остаётся в достигнутом положении, состояние «открыта»; убрать препятствие, закрыть и снова открыть — работает как раньше; обычное открытие на свободном месте не меняется; на выход дверь по-прежнему открывается.

### Этап 156: подъём руки с руля при переключении передач

- Рука при переходе от руля к рычагу КПП и обратно теперь поднимается над плоскостью руля: раньше она шла по прямой от обода к рычагу и на некоторых машинах проходила сквозь руль.
- Величина подъёма — `driver_hands_regrip_lift`, та же, что у обычного перехвата руля (`driver_hands_regrip`). Направление — от плоскости руля в сторону водителя, поэтому рука уходит от обода, а не в приборную панель.
- Максимум подъёма приходится примерно на первую пятую часть пути, а не на середину: в начале рука ещё рядом с ободом, и клиренс нужен именно там; дальше она уже над салоном и только опускается на рычаг. Подъём идёт по приподнятой косинусоиде с нулевым наклоном на старте, в максимуме и на посадке, поэтому кисть не срывается с обода рывком. Дуга `driver_hands_gear_path` продолжает работать по прежней синусоиде и складывается с подъёмом.
- При возврате руки на руль подъём действует так же: рука не идёт от рычага напрямую сквозь руль, а поднимается и садится на обод. Для руля, повёрнутого при переключении, направление пересчитывается каждый кадр вместе с плоскостью руля.
- Проверка: переключать передачи с прямым и повёрнутым рулём, в обе стороны (`driver_hands_gear_auto` и ручные переключения) — рука обходит обод сверху и не проваливается сквозь руль; при `driver_hands_regrip_lift = 0` поведение возвращается к старому прямому пути; обычный перехват руля не меняется.

### Этап 157: люфт только у нерулевых колёс

- Люфт сломанного колеса (`broken_axis_play`) больше не выдаётся рулевым колёсам: у них ось вращения остаётся строго перпендикулярной оси поворота, как у целого колеса. Нерулевые колёса по-прежнему качаются в пределах `±play`.
- Причина: люфт — это свободный наклон колеса из плоскости вращения, а рулевой привод работает вокруг оси поворота и на этот наклон не действует. Сломанное рулевое колесо в повороте ложилось наружу (боковая сила давит на шину ниже ступицы), а после поворота сохраняло наклон, потому что внутри полосы нет возвращающего момента. Наклонённая шина давала тягу в сторону наклона, и машину тянуло в эту сторону, а в повороте не хватало поворота; наполовину снятое сцепление и уменьшенный радиус делали это заметнее.
- Угол руля при этом читается по оси поворота и наклон не показывает, поэтому ни водитель, ни рулевой привод не могли его скомпенсировать: привод просто не имел проекции на эту степень свободы. Отсюда и «тянет в сторону» без видимого люфта в руле.
- Наклон рулевого колеса, как и у целого, гасится пост-шаговой проекцией оси, поэтому геометрия передка остаётся стабильной и на кочках.
- Проверка: пробить переднее (рулевое) колесо — машина едет прямо, рулится и поворачивает без увода в сторону и без «залипания» руля; пробить заднее (нерулевое) — колесо по-прежнему качается; после ремонта и save/load поведение не меняется.

### Этап 158: взаимоисключающие двери

- У двери появился необязательный ключ `exclusive_group` в секции кости в ltx модели (там же, где `non_enterable`, `spring_loaded` и прочие настройки двери). Двери с одинаковым непустым значением не могут быть открыты одновременно: пока одна открыта, открытие другой запрещено. Пустое или отсутствующее значение означает «без ограничений», поэтому старые конфиги работают как раньше.
- Запрет срабатывает только на новое открытие. Дверь, которая уже открывается или открыта, всегда доводится до конца, иначе полотно осталось бы полуоткрытым с мёртвым мотором. Закрывающаяся дверь группу освобождает, сломанная — занимает: её полотно висит открытым, пока дверь не починят.
- Ограничение действует на все способы открыть дверь: обычное использование из салона и снаружи, скриптовые `DoorOpen`/`DoorSwitch`, багажник, цепочку `doors_use_recursive` и выход из машины. Цепочка при отказе останавливается, а не повторяет попытку каждый кадр.
- Выход из машины выбирает ближайшую дверь, которую ещё можно открыть; если все двери заблокированы открытым партнёром, выход не начинается, и игрок остаётся в машине. Через уже открытую дверь выход работает как раньше.
- `DoorOpen` и `DoorSwitch` теперь возвращают `false`, если открытие запрещено ограничением (раньше `true` означало только «такая кость есть»). `DoorClose` не меняется.
- Сохранения: группа берётся из конфига и в сейв не пишется. Старое сохранение, сделанное до этой настройки (или скрипт, открывший обе двери в обход), может содержать обе двери открытыми; при загрузке они остаются как есть, и ограничение снова начинает действовать после того, как лишнюю дверь закроют. Формат сейва и сетевой пакет не меняются.
- Цепочку `doors_use_recursive` и её двери в группу лучше не включать: цепочка открывает двери последовательно и при отказе останавливается, не дойдя до конца. Пружинные двери ведут себя как обычные: запрет действует в момент начала открытия, а дальше полотно доводит пружина.
- Проверка: открыть одну дверь, подойти к партнёру — он не открывается ни снаружи, ни из салона, ни скриптом, ни через багажник; закрыть первую — партнёр открывается; во время открытия первой партнёр уже заблокирован; сломать одну дверь — вторая остаётся заблокированной до ремонта; сесть в машину и выйти при открытом партнёре — выход идёт через свободную дверь, а при обеих занятых игрок остаётся в машине; обычная машина без ключа ведёт себя как раньше.

### Этап 159: два режима направления трения колеса

> Исторический этап. Переключатель удалён, сохранено штатное направление трения. В ODE снижение бокового сцепления при блокировке задаётся через `friction2_lock_factor`.

- Переменная `rs_car_wheel_friction_direction` доступна из консоли. `0` — точный legacy-режим: для не-AWD машин трение направлено по продольной оси машины, для AWD в передаче — по старой формуле оси колеса, в нейтрали — снова по оси машины. `1` — новый физически корректный режим: продольная ось пятна контакта считается как пересечение плоскости колеса и плоскости контакта (`cross(contact_normal, wheel_axle)`) для всех колёс, приводов и состояний.
- В режиме `1` ось автоматически учитывает руление, кембер и уклон; вырожденные случаи откатываются к старой формуле оси колеса, затем к оси машины. Коэффициенты `mu`, `mu2` и `friction2_*` в обоих режимах одинаковые, чтобы сравнение показывало только влияние оси.
- Команда зарегистрирована только в нерелизных сборках (`#ifndef MASTER_GOLD`): в Release (и в Shipping, если для него включён `MASTER_GOLD`) её нет в списке команд, переменная остаётся `false`, поэтому Release работает в legacy-режиме.
- Тип переменной заменён с `BOOL` на `bool`, чтобы её можно было зарегистрировать через `CCC_Boolean` и не использовать WinAPI-типы в общем коде.
- Проверка: в Debug/RelWithDebInfo сравнить `0` и `1` на не-AWD машине (разница осей хорошо видна в повороте), на AWD в передаче (старая и новая формулы оси колеса, разница заметна на уклонах и кембере), на AWD при сбросе газа (в legacy ось меняется при переходе в нейтраль, в новом режиме — нет). В Release команда в `help` отсутствует, поведение машин не меняется.

### Этап 160: эффекты торможения только при реально тормозящих колёсах

- Комбинация «газ + тормоз» включает режим burnout: тормозятся только неведущие тормозные колёса. У полноприводной машины неведущих колёс нет, поэтому фактического торможения не происходит — это задумано.
- Раньше в этом состоянии всё равно выставлялся общий флаг торможения, и из-за него загорались стоп-сигналы, а при отпускании педали играл звук отпускания тормоза, хотя ни одно колесо не тормозило.
- Теперь стоп-сигналы и задержка их включения опираются на наличие колеса с ненулевым фактическим тормозным моментом, а не на комбинацию клавиш. Звук отпускания тормоза играет только если в предыдущих физических шагах машина действительно тормозила.
- Отпускание тормоза обнуляет фактический тормозной момент колеса, поэтому эффекты гаснут сразу.
- Приборы тормозного давления `brakes_pressure` и `brakes_pressure_apply` тоже получали состояние тормоза из общего флага, который выставляется и в burnout. Теперь одного флага недостаточно: телеметрия приборов дополнительно требует фактический тормозной момент хотя бы на одном колесе, как и проверка стоп-сигналов. На AWD при газе и тормозе стрелки приборов остаются на месте; обычное торможение двигает их как раньше, поведение ручника не менялось.
- Проверка: AWD, газ + тормоз — машина не тормозит, стоп-сигналы не горят, звука отпускания тормоза нет, приборы тормозного давления неподвижны. RWD/FWD, газ + тормоз — burnout неведущих колёс, стоп-сигналы горят, приборы показывают торможение. Обычное торможение с хода — стоп-сигналы загораются с задержкой 0.1 с, гаснут после отпускания, звук отпускания есть, приборы отклоняются и возвращаются после отпускания. Ручник — стоп-сигналы горят, пока он зажат; приборы на ручник не реагируют, как и раньше. Машина с нулевыми `break_torque` и `hand_break_torque` на всех колёсах не зажигает стоп-сигналы и не играет звук торможения. AI-машины ведут себя так же.

### Этап 161: тормоз при переключении на турель

- Переключение на турель по клавишам `kWPN_1`…`kWPN_6` вынесено в `CCar::SelectTurret()`. Поведение выбора турели не изменилось: включается выбранная турель, остальные выключаются, а для турели без `combine_input` отпускаются клавиши вождения.
- Как и при выходе из машины, переход с водительского места на турель ставит машину на ручник. Если в момент переключения зажат sprint, ручник не ставится (а уже стоящий — снимается), поэтому машина продолжает катиться.
- Возврат с турели на водительское место снимает ручник. Переключение между турелями состояние ручника не меняет.
- Sprint определяется так же, как при выходе: `LSHIFT`/`RSHIFT` или кнопка геймпада `kSPRINT_TOGGLE`. Если ввода нет (dedicated-сервер без `pInput`), sprint считается не зажатым.
- При открытии инвентаря машины `ReleaseInput()` по-прежнему снимает ручник как часть общей очистки зажатых клавиш. Переключение турели вызывает ту же очистку без снятия ручника, поэтому решение о тормозе остаётся за переключением. Сами `PressBreaks()`/`ReleaseBreaks()` не менялись.
- Проверка: без sprint переключение на турель — машина стоит на ручнике, стоп-сигналы горят; с зажатым sprint — не встаёт на ручник; возврат на водительское место снимает ручник; переключение между двумя турелями не дёргает ручник; выход из машины ведёт себя как раньше.

### Этап 162: посадка в высокие грузовики

- Посадка проверялась по лучу из точки между камерой и центром тела игрока. Эта точка ниже прицела примерно на 0.2–0.4 м. У машин с низкой дверью луч всё равно попадал в дверь, а у высоких грузовиков нижняя кромка двери находится около уровня глаз: при взгляде снизу в проём луч проверки проходил под дверью, хотя прицел смотрел в проём. Из-за этого посадка иногда не срабатывала, а прыжок помогал — он поднимал и камеру, и центр тела.
- Теперь вход разрешается, если через проём проходит луч из камеры или прежний луч из средней точки тела. Проверка камерой соответствует тому, куда игрок целится; проверка средней точкой сохранена для низких машин и вида от третьего лица.
- Физика и телепорт в сиденье не менялись. Открытие/закрытие двери и выход из машины работают как раньше: нажатие на саму дверь по-прежнему переключает её, а посадка идёт только через свободное пространство проёма.
- Проверка: высокий грузовик, взгляд снизу в нижнюю половину открытого проёма — посадка срабатывает без прыжка; верхняя половина проёма и низкие машины работают как раньше; вид от третьего лица не сломан; наведение на кузов или мимо проёма не сажает в машину; закрытая дверь по-прежнему открывается, а не сажает.

### Этап 163: модель игрока на турели

- В `[mounted_weapon_definition]` добавлены ключи `gunner_place_bone`, `gunner_position`, `gunner_direction`, `gunner_anim`. Привязка работает только при заданной кости; без неё модель остаётся на водительском месте.
- `gunner_place_bone` — кость основания турели (yaw, у UAZ `machine_gun_tower`), а не орудия: модель должна поворачиваться вместе с башней, но не наклоняться за стволом.
- `gunner_position` — смещение в пространстве кости (метры), `gunner_direction` — углы HPB в градусах, как одноимённые ключи машины.
- База позы стрелка всегда собирается из стоячих `legs_idle`, `m_torso_idle` и `m_head_idle`; у головы свой цикл, поэтому она не схлопывается. `gunner_anim` — необязательный список циклов через запятую, которые играют поверх этой базы. Каждый цикл закрывает только свою партицию скелета, поэтому торсовая анимация (`norm_torso_4_aim_1`) оставляет ноги и голову стоячими, а полный цикл заменяет все слои. Пустой `gunner_anim` оставляет чистую стоячую стойку.
- Примеры: `gunner_anim = norm_torso_4_aim_1` — стоять с прицельным торсом; `gunner_anim = norm_idle_0, norm_torso_4_aim_1, head_idle_0` — задать ноги, торс и голову по отдельности. Порядок важен только для циклов одной партиции и для полного цикла: следующий цикл в той же партиции заменяет предыдущий.
- Позиция стрелка пересчитывается после `UpdateCL()` турели: скелет инвалидируется и пересчитывается заново (`CalculateBones_Invalidate()` + `CalculateBones(TRUE)`), а трансформ кости берётся из `LL_GetTransform`. `Bone_GetAnimPos` не используется: он копирует кость и оставляет translation до пересчёта, поэтому у кости, смещённой от оси yaw, позиция отставала на кадр.
- Состояние gunner включается, когда активна турель с `gunner_place_bone`, и снимается при деактивации, выходе из машины и уничтожении. Переключение сбрасывает `m_steer_anim_state`, поэтому остатки руления не проигрываются.
- В gunner-состоянии отключаются анимации руления, `steer_Vehicle` водительского места и HUD-руки; `SetVehicleAnimationsEnabled(true)` после паузы не возвращает рулевой цикл.
- Видимость: в первом лице модель скрывается целиком (и `UpdateDriverBoneHidePositions` не трогает кости), в третьем — показывается как обычно. Видимость пересчитывается при входе/выходе из gunner-состояния и при смене камеры. Проверки видимости используют уже сохранённое состояние стрелка, а не повторный поиск активной турели: скриптовая активация турели у чужой машины не должна переключать модель этого водителя.
- `m_sits_transforms` остаётся водительским местом: посадка, выход, телепорт и двери работают по нему; позиция на турели применяется поверх только в `UpdateEx`. Пока активен стрелок, `VisualUpdate()` не переписывает трансформ сиденья: иначе при обновлении машины после актёра модель возвращалась на место водителя.
- Тестовый конфиг `veh_uaz_u_07_gun` (`veh_uaz_army_gun`): `gunner_place_bone = machine_gun_tower`, `gunner_position = 0.0, -1.15, -0.4`, `gunner_direction = 0.0, 0.0, 0.0`, `gunner_anim = norm_torso_4_aim_1` (только торс, ноги и голова остаются в стоячей стойке).
- Проверка: сесть в UAZ, переключиться на турель — модель стоит у пулемёта (с торсовой анимацией ноги остаются стоячими, а не в водительской позе), поворачивается с башней и не наклоняется за стволом; в первом лице не видна, в третьем видна и вращается; список из нескольких циклов (ноги/торс/голова) собирается без провалов; возврат на место — обычные idle и руление; вход/выход и save/load не оставляют модель в позе стрелка. Турели без `gunner_place_bone` ведут себя как раньше.

### Этап 164: вид камеры и состояние стрелка в save/load

- Камера и активная турель сохраняются в двух местах: в обычном клиентском пакете `CCar::save`/`CCar::load` (это основной путь при выключенном `AdvancedSerialization`) и в необязательном чанке `CCar::Serialize` (`CCar::driver_state`) для новой системы сохранений. Зум, углы и дистанция камеры не сохраняются — при загрузке восстанавливается только сам вид камеры.
- У занятой машины сохраняется текущий `active_camera->tag`; у оставленной — `saved_camera`, запомненный при последнем выходе. Вид применяется через `OnCameraChange(saved_camera)`: сразу при посадке либо в первом `UpdateEx`, если машина загрузилась уже с водителем.
- Активность турели (`m_bActive`) и указатель `m_gunner_turret` не входят в spawn-данные. Индекс сохранённой турели складывается в `m_pending_turret_index` и применяется один раз после появления водителя: турель активируется, `UpdateGunnerState` при наличии `gunner_place_bone` включает позу стрелка и видимость. При выходе ожидающий индекс сбрасывается, поэтому выход с турели не возвращает на неё после загрузки.
- Поля камеры и турели дописаны в конец клиентского пакета отдельным блоком с меткой: старые сейвы без метки загружаются с видом камеры по умолчанию и обычным водительским местом, а данные скриптового binder, идущие следом за состоянием машины, не читаются как камера. Индекс турели проверяется позже, когда `SpawnInitPhysics` уже создал турели.
- Проверка: сесть в машину, переключить вид, пересесть на турель и сохраниться; после загрузки активна та же турель, модель стоит у пулемёта, вид камеры тот же. Отдельно: сохраниться в третьем лице на водительском месте и загрузиться — камера остаётся третьей; зум после загрузки сбрасывается.

### Этап 165: без салонного приглушения на турели

- `CCar::UpdateInteriorSoundFactor()` применяет салонные правила только к первому лицу в кабине: `CabinView = FirstPersonView && !IsGunnerActive()`.
- За турелью в первом лице `psSoundCarFactor` остаётся `1.0`, салонный low-pass (`CarCabinSound::SetCabinMuffling`) снимается, а открытые двери больше не меняют громкость: стрелок стоит снаружи, а не в салоне.
- Возврат на водительское место и выход из машины возвращают обычное интерьерное приглушение; третье лицо, как и раньше, его не получает.
- Проверка: сесть в машину, перейти на турель в первом лице — двигатель, выстрелы и мир звучат без салонного фильтра; вернуться за руль — приглушение снова появляется; переключение первого и третьего лица не оставляет включённый low-pass.

### Этап 166: направление открытия дверей, капотов и багажников

- Сторона открытия створки теперь определяется физически: нормаль полотна сравнивается с направлением от начала координат машины к центру масс полотна. Начало координат находится внутри кузова, а полотно снаружи, поэтому этот вектор всегда выходит из машины и однозначно задаёт сторону открытия для боковых дверей, капота, крышки багажника и дверей нестандартной формы. Начало координат выбрано вместо центра масс родительского элемента, потому что у рекурсивной двери родитель уже находится снаружи кузова.
- Раньше сторона определялась по протяжённости кузова вдоль нормали полотна. У капота кузов лежит и под полотном (моторный отсек, рама), и над ним (крыша, стойки), поэтому большая сторона зависела от геометрии конкретной модели и могла оказаться внутренней. Из-за этого знак открытия переворачивался, и капот после открытия уезжал в закрытое положение (или наоборот).
- Ось, вдоль которой полотно уходит от петли, выбирается по наибольшей абсолютной проекции оси петли на локальные оси двери. Раньше сравнение шло по знаковым компонентам, и у кости с осью, направленной в отрицательную сторону, за направление полотна могла приниматься его толщина.
- Ключ `pos_open_invert` в user data модели больше не читается и не нужен: знак вычисляется из геометрии. Старые модели могут содержать этот ключ, но он больше не влияет на поведение, и его можно удалить из данных модели.
- Если центр масс полотна почти лежит в плоскости, проходящей через начало координат машины, используется запасная точка — центр масс родительского элемента.
- Проверка: у `uaz_army_gun` капот открывается в привычную сторону и не перескакивает в закрытое положение; боковые двери, крышка багажника и пружинные двери открываются как раньше; после перезагрузки и с новых сохранений направление не меняется.

### Этап 167: камера третьего лица на турели и служебные исправления

- В `[mounted_weapon_definition]` добавлен необязательный `cam_pos_rel_look` — смещение точки вращения камер третьего лица от кости стрелка, а если `gunner_place_bone` не задан — от кости поворота турели (сначала `rotate_y_bone`, затем `cam_bone`, затем `rotate_x_bone`; формат и порядок осей как у `cam_pos_rel`: смещение в пространстве кости). Читается из user data модели, затем из секции машины; отсутствие ключа сохраняет прежнюю точку вращения от центра машины.
- Пока турель активна, `EctSecondCam`, `EctThridCam` и `EctFourthCam` строят орбиту вокруг неё: точка вращения — `gunner_place_bone` (или кость поворота турели) плюс `cam_pos_rel_look`. Это привязано к активной турели, а не к состоянию стрелка: дистанционная турель без `gunner_place_bone` тоже задаёт точку вращения. Первое лицо, `EctFiveCam` и водительское место не меняются. Ограничения по земле и воде по-прежнему применяются к готовой точке.
- Позиция стрелка пересчитывает скелет только когда это действительно нужно: у нефизической турели — при изменении углов `m_cur_x_rot`/`m_cur_y_rot` или смене визуала, у физической — каждый кадр, потому что её кости двигает ODE. Раньше безусловные `CalculateBones_Invalidate()` + `CalculateBones(TRUE)` выполнялись каждый кадр даже в покое. Актуальность трансформа для камеры сохраняется: `UpdateGunnerPlace()` вызывается до `cam_Update()` и успевает пересчитать скелет при повороте.
- Неизвестный цикл из `gunner_anim` теперь пишется в лог как предупреждение `Msg` с именем цикла и секцией машины. Поза при этом остаётся базовой стоячей, молчаливого переключения нет.
- `gunner_position`/`gunner_direction` читаются только из `[mounted_weapon_definition]`; водительское место использует `driver_position`/`driver_direction` из `[car_definition]`. Раньше имена совпадали, и fallback мог смешать турельные ключи с водительскими; теперь имена разные. Привязка по-прежнему включается одной костью `gunner_place_bone`; без смещения/поворота стрелок ставится в начало кости.
- Проверка: сесть за турель UAZ, включить любое третье лицо — камера облетает стрелка и башню, а не центр машины; отсутствие ключа возвращает старое поведение (орбиту от центра машины), а нулевое значение ставит точку вращения ровно на кость турели; поворот башни в покое не дёргает модель, при наведении модель и камера идут без отставания; опечатка в `gunner_anim` видна в логе.

### Этап 168: диагностика пропадающей вспышки турели

- В `CCarWeapon::OnShot` убран случайный дубль: `StartFlameParticle()` и `StartSmokeParticle()` вызывались дважды, то есть на каждый выстрел создавалось по две огненные и по две дымовые группы вместо одной. Это не лечило видимость, только удваивало число частиц.
- Причина мигания спрайтовой вспышки — не свет, а жизненный цикл частиц. С рефакторинга `75b74798b1` огонь и дым для каждого выстрела создаются заново. `Particles::Details::Create` только кладёт объект в `ps_active_deffer`; `Play()` запускает визуал сразу, но первый `OnFrame` и пространственная регистрация происходят лишь на следующем кадре, а `m_iLifeTime` отсчитывается от момента создания (у группы `weapons\generic_weapon_btr` — 100 мс). При просадке кадра или низком FPS объект успевает умереть до первого рендера; при 30 FPS он живёт 2 кадра, при 20 FPS — один.
- Свет здесь ни при чём: `light_time` = 0.3 с обновляется на каждый выстрел (интервал 900 rpm — 0.067 с), поэтому во время очереди свет горит непрерывно и мигать не может. Он лишь рисуется из `CCar::renderable_Render`, то есть только в кадрах, где сама машина попала в динамический список.
- Отдельно: у турели `IsHudModeNow()` всегда `false`, поэтому её частицы не обновляются локально, в отличие от оружия игрока в первом лице, и целиком зависят от глобального отложенного апдейта.
- Исправление: турели возвращены на прежний путь «объект на каждый выстрел», как у оружия игрока; переиспользование объектов из прошлого коммита отключено (`m_bReuseShotParticles = false`), потому что в игре переиспользуемая вспышка так и осталась невидимой.
- Первый кадр world-space частиц теперь прогоняется синхронно сразу после `Play()` в кадре выстрела: для дыма включается live update, чтобы первый `OnFrame` сразу породил частицы, затем вызывается `Update(Device.dwTimeDelta)`. Частицы спавнятся и регистрируются в пространственной базе до рендера кадра выстрела, поэтому просадка кадра не может уничтожить вспышку раньше её первого показа. Оружие игрока в руках (HUD) не затронуто: там частицы по-прежнему обновляет `UpdateEffects`.
- Проверка: стрельба с турели UAZ/PAZ в третьем лице и в первом лице, в том числе при просадках FPS; вспышка присутствует на всей очереди, а не только на первых выстрелах; после прекращения огня частицы догорают и исчезают, в простое ничего не горит; оружие игрока в руках стреляет с прежней вспышкой.
- Ссылки на эффекты проверены по `particles.xr`: `weapons\generic_weapon_btr` (огонь `[stationary_mgun]`), `weapons\generic_weapon08` (огонь `[mounted_weapon]`), `weapons\generic_shoot_00` (дым) и `weapons\generic_shells` присутствуют. DLTX-патч `mod_system_ixray.ltx` для `[stationary_mgun]` добавляет только `shell_particles` и не переопределяет `flame_particles`/`smoke_particles`, поэтому битых ссылок нет.

### Этап 169: перераспределение мощности только с колёс без сцепления

- `SWheelDrive::UpdatePower()` больше не сравнивает угловые скорости колёс через `DiffSpeed()`. Источником переноса по-прежнему считается только ведущее колесо без контакта с землёй (`!collision_params.traction`) или в пробуксовке (`collision_params.buxe`), поэтому мощность не отбирается у здоровых колёс на земле. Сломанное колесо само по себе плохим не считается, пока у него есть контакт и нет `buxe`.
- Доля переноса с плохого колеса задаётся не бинарным флагом, а плавной величиной `collision_params.diff_slip`: `0` — колесо держит сцепление, `1` — колесо в воздухе, между ними — колесо в `buxe`. Для `buxe` значение считается как `1 - wheel_lin_speed / (wheel_speed * wheels_spin_factor_stop)` (тот же множитель `0.95` для ведуще-рулевых колёс) и ограничивается `0..1`. Точка отсчёта привязана к порогу выхода из `buxe` (`wheels_spin_factor_stop`), а не к порогу входа: перенос плавно гаснет ровно в момент, когда колесо возвращает сцепление и флаг сбрасывается, и в полосе гистерезиса `start..stop` нет мёртвой зоны, где `buxe` стоит, а дифференциал не видит проскальзывания. На входе возможен небольшой разовый шаг (доли процента, для дефолтов — единицы процентов), который скрывает сглаживание. Именно `diff_slip`, а не сам флаг `buxe`, определяет величину переноса.
- Для `N` ведущих колёс, `B` плохих и `H = N - B` здоровых цель плохого колеса — `base = max(diff_lock_power_min, 1 - k * diff_slip)`, освобождённая доля — `R = Σ(1 - base)` по плохим колёсам, цель здорового — `1 + R / H`. При `k ≤ 1` и `diff_lock_power_min = 0` это сводится к прежним `1 - k * diff_slip` и `1 + k * S / H`; при `k > 1` ограничение снизу не даёт отрицательного момента. Сумма целей всегда равна `N`, поэтому мощность не теряется и не появляется. При `H == 0` (все ведущие колёса в пробуксовке или в воздухе) освобождённая доля делится между ними пропорционально тому же остатку `base_i`: цель — `N * base_i / Σ base`, поэтому колесо с меньшим проскальзыванием получает больше, а сильнее проскользнувшее — меньше. Если `Σ base == 0` (возможно только при `diff_lock_power_min = 0`, когда все колёса полностью проскользнули или находятся в воздухе), сохраняется равная доля `1`.
- `diff_lock_power_min` (`[car_definition]`, по умолчанию `0.01`) — нижняя граница `base`: колесо, полностью потерявшее сцепление или висящее в воздухе, всё равно получает небольшую долю момента и продолжает вращаться, а не останавливается. Освобождённая доля уменьшается настолько же, поэтому сумма целей остаётся `N`. Значение ограничивается `0..1`; `0` возвращает полное снятие.
- `k = max(diff_lock_power, 0)` больше не ограничивается сверху. Это `1 / slip_full`: полное снятие наступает при `diff_slip = 1/k`, то есть при коэффициенте проскальзывания `s = s_stop + (1 - s_stop) / k`, где `s = 1 - wheel_lin_speed / wheel_speed`, а `s_stop = 1 - wheels_spin_factor_stop`. Для карпака (`0.86/0.88`, `s_stop = 0.12`) это `k = 1` — 100 % (только буксование на месте), `k = 2` — 56 %, `k = 4` — 34 %, `k = 10` — 21 %, то есть почти сразу после входа в `buxe`. Так существующие значения от `0.5` до `2.9` (и три машины с `10`) теперь задают более раннее полное снятие, а не насыщение на `1`. При `diff_lock == false` все коэффициенты плавно возвращаются к `1`.
- Сглаживание задаётся ключом `diff_lock_speed` (1/с, по умолчанию `10`; `0` оставляет коэффициенты неизменными, то есть отключает перераспределение, а значение `≥ 1/fixed_step` даёт мгновенный переход). Скорость одинакова для всех колёс, поэтому сумма коэффициентов сохраняется и во время переходного процесса. `m_diff_lock_overpower` теперь пересчитывается после обновления коэффициентов; нормировка в `Parabola()` осталась страховкой и при новой формуле практически не срабатывает.
- `wheel_diff_power` инициализируется `1` безусловно в `SWheel::Load()`, даже если у колеса нет собственной секции. Неиспользуемый `DiffSpeed()` удалён.
- Статусы `traction`/`buxe` обновляются в `UpdateWheelPhysics()` после `UpdatePower()`, поэтому перераспределение использует состояние предыдущего физического шага (задержка 8–16 мс). Это осознанно: перенос вызовов усложнил бы порядок шага.
- Проверка: ровная дорога и повороты — все коэффициенты `≈1`; одно колесо в воздухе или в `buxe` — у него `diff_power` плавно снижается до `diff_lock_power_min`, у остальных растёт; при полной пробуксовке `diff_slip → 1` и коэффициенты выходят на `diff_lock_power_min` и `1 + (1 - diff_lock_power_min)/(N-1)`, то есть колесо в воздухе продолжает медленно вращаться; при лёгкой пробуксовке перенос частичный и меняется без ступеньки; порог полного снятия соответствует `k` (для карпака при `2` — около 56 % проскальзывания, при `4` — около 34 %, `diff_lock_power = 0` полностью отключает перенос); `diff_lock_power_min = 0` возвращает прежнее полное снятие, а `1` уравнивает все колёса; два плохих — здоровые получают `N/(N-2)`; все ведущие в `buxe` с разным проскальзыванием — колесо с меньшим `diff_slip` получает больше, с большим — меньше, сумма остаётся `≈N`; все полностью проскользнули или машина в прыжке (все `diff_slip = 1`) — равная доля `1`; ручник, торможение и нейтраль не меняют распределение; сумма коэффициентов в `rs_car_info` остаётся `≈N`, а `diff_slip` виден в отладочной панели рядом с `diff_power`.

### Этап 170: настоящая причина невидимой вспышки турели — несовпадение сигнатур

- Объяснение этапа 168 (частицы умирают до первого рендера) оказалось неверным. Группа `weapons\generic_weapon_btr` действительно живёт 100 мс, но при 30–60 FPS этого хватает хотя бы на один кадр; на практике вспышка отсутствовала полностью, а не мигала. Удаление двойного вызова `StartFlameParticle()`/`StartSmokeParticle()` из этапа 168 остаётся в силе — это был реальный дубль.
- Причина найдена по отладочному логу: `CCarWeapon::get_CurrentFirePoint()` и `CCarWeapon::get_ParticlesXFORM()` были объявлены без параметра `bool need_invalidate = false`, который есть у базовых методов `CShootingObject`. Такая функция не переопределяет базовую, а скрывает её. Огонь и дым запускаются через базовый класс, вызов разрешается по базовой сигнатуре и попадает в заглушки `CShootingObject`, возвращающие `zero_vel` и `Fidentity`.
- Поэтому каждая группа огня и дыма создавалась в начале координат мира: в логе `at=(0.00 0.00 0.00)` при стволе на `(256.26 -3.18 547.11)`, то есть далеко за пределами видимости и вне frustum. Пули, звук и свет работали, потому что `OnShot` берёт `m_fire_xform` напрямую.
- Исправление: в `CCarWeapon`, `CWeaponMounted`, `CWeaponStatMgun` и `CHelicopter` сигнатуры приведены к базовым — добавлены `bool need_invalidate = false` и `override`; в определениях `.cpp` параметр оставлен безымянным.
- Механизм из `a35dec0524` убран: reuse-режим (`m_bReuseShotParticles`, постоянные `m_pFlame*`/`m_pSmoke*`) нигде не включался и был мёртвой веткой, а синхронный первый `Update()` с `SetLiveUpdate(true)` больше не нужен — он компенсировал ошибочную теорию и заодно менял шаг дыма у всего оружия, а не только у турелей. От коммита оставлено только удаление дубля вызовов в `CCarWeapon::OnShot`; огонь и дым идут штатным путём «объект на выстрел».
- Проверка: после пересборки вспышка и дым должны появляться у ствола турелей UAZ/BTR, у стационарного пулемёта и у вертолёта. Если спрайт всё ещё мигает при низком FPS, это отдельный вопрос времени жизни из этапа 168, но не причина полного отсутствия.

### Этап 171: отдельный ключ полярности engine-створок

- Полярность `engine_door` вынесена из знака `joint_vel` в ключ секции кости `engine_door_open_when_off` (bool, по умолчанию `true`). `true` — створка открыта при выключенном двигателе и закрыта при включённом, то есть прежнее поведение; `false` — наоборот.
- Для каждой створки хранится флаг `open_when_off`, а целевое состояние считается как `engine_on ? !open_when_off : open_when_off`. Он используется и при загрузке (`BuildLocalTarget()`/`ApplyEngineDoorState()`), и при пуске/остановке (`SwitchEngineDoors()`), поэтому загруженная поза и мотор больше не расходятся.
- `joint_vel` теперь задаёт только скорость створки: в `Switch()` берётся `_abs(velocity)`, а направление выбирается по разнице текущего и целевого угла. Знак `joint_vel` на положение «открыта/закрыта» больше не влияет.
- Конфиги `murcielago` и `paz` не менялись: без нового ключа они сохраняют текущее поведение. Чтобы створка была закрыта при выключенном двигателе, в её секцию добавляется `engine_door_open_when_off = false`.
- Проверка: сборка не выполнялась. Нужен ручной прогон `veh_murcielago`/`veh_paz_u_*`: с ключом по умолчанию створки ведут себя как раньше, с `false` — меняют начальное положение; перезагрузка сохранения не должна перекидывать створку в противоположное состояние.

### Этап 172: `driver_hands_elbow_out` для локтей на руле

- Добавлен параметр `driver_hands_elbow_out` (`0..1`, по умолчанию `0`) — насколько локоть уходит от текущего направления к наружному при повороте руля. Доля перехода считается отдельно для каждой руки по её фактическому ходу вокруг руля: `elbow_out * clamp(|фактический угол кисти − home| / 180°, 0, 1)`. У исходного хвата доля равна нулю, на противоположном конце руля — единице, между ними — пропорционально. Поэтому рука, прошедшая половину дуги (например, при руле 90°), получает диагональный вынос, а дошедшая до противоположного конца — полный наружный; при `elbow_out = 0` поза не меняется. Для руки, идущей по верхней дуге руля, доля растёт линейно на всём ходе от 0 до 180°. Для руки, идущей по нижней дуге, первые 45° — мёртвая зона: локоть остаётся в настроенном направлении, а затем доля растёт от 0 до 1 на оставшихся 135° (от 45° до 180°). Какая дуга у руки, определяется по направлению её фактического хода от домашнего хвата — тем же направлением «к верху», по которому строится траектория перехвата. При стандартных хватах на 9 и 3 часах на повороте одна рука идёт по верху, а вторая по низу; при обратном повороте они меняются местами. Само направление вращения руля на это не влияет.
- Фактический угол берётся в нейтральной системе руля: у руки, которая просто поворачивается с рулём, это `home + WheelAngle`, у перехватывающей — её локальный угол фазы плюс поворот руля (`LeftLocal`/`RightLocal` + `WheelAngle` + фазовая добавка). Поэтому после перехвата локоть ведёт себя по тому, где кисть находится сейчас, а не по углу руля. Если кисть вернулась в исходную точку, в том числе во время обратного хода перехвата или после нескольких оборотов руля, вынос локтя снова равен нулю и к руке не применяется поза, предназначенная для другого конца руля.
- «Наружу» берётся от плеч (`l_upperarm`/`r_upperarm`), а не от осей руля: на 180° локальные оси руля уже перевёрнуты. Для левой руки это направление от правого плеча к левому, для правой — наоборот; при совпавших плечах используется fallback по X модели. Сторона остаётся стороной плеча и после перехвата: меняется только доля выноса, поэтому локоть не перекидывается через корпус.
- `SolveLimb()` прибавляет `PoleOffset` к текущему вектору «локоть − плечо», поэтому для точного наружного положения смещение компенсирует этот вектор. В результате при `elbow_out = 0` поза полностью совпадает с прежней, а при полном значении локоть действительно уходит наружу, а не остаётся смесью старого и нового направлений.
- Параметр применяется к обеим рукам независимо от перехвата: он меняет только полюс IK, а не точку хвата. При переключении передач рука на рычаге по-прежнему уходит в `driver_hands_gear_*_elbow`; наружное влияние снимается существующим блендингом к полюсу рычага.
- Проверка: сборка не выполнялась. Нужен визуальный прогон `veh_gaz24` или другой машины с `driver_hands = true`: `elbow_out = 0` не меняет позу; при `0.5` и `1.0` проверить руль `0/45/90/135/180°` в обе стороны, перехват и его обратный ход, `driver_hands_shoulder_width`, `driver_hands_rotation` и переключение передач. Отдельно проверить обе дуги: на верхней вынос растёт линейно, на нижней первые 45° локтя нет, а с 45° до 180° он плавно уходит наружу. Затем убедиться, что при возврате кисти в исходный хват локоть возвращается к базовой позе, а не остаётся вынесенным как на другом конце руля; проверить, что локоть не уходит в дверь/сиденье на машинах с узким салоном.

### Этап 173: единое имя `camera_pos_look`

- Ключ позиции второй камеры переименован из `camera_pos_lookat` в `camera_pos_look`, чтобы имя совпадало с секцией камеры `[car_look_cam]`. Остальные позиции уже согласованы: `camera_pos_firsteye` ↔ `[car_firsteye_cam]`, `camera_pos_free`/`camera_pos_free2` ↔ `[car_free_cam]`.
- Старое имя больше не читается: движок берёт `camera_pos_look`, при его отсутствии — `camera_pos_firsteye`, затем `camera_pos`. LA-совместимые наборы машин переименованы в своих `.ltx` (58 активных конфигов), поэтому fallback не нужен.
- `CarConfig`/`CarEditor`: поле `CamPosLookAt` переименовано в `CamPosLook`; редактор читает и пишет только `camera_pos_look`. Подпись в UI — `Cam Look`.
- Проверка: сборка не выполнялась. Нужно открыть машину в Cars Editor — значение `camera_pos_look` должно читаться и сохраняться; в игре вторая камера должна остаться на прежней позиции.

### Этап 174: удаление пятой камеры `EctFiveCam`

- `EctFiveCam` удалена из `ECarCamType`; массив камер и позиций теперь `EctFirstCam`..`EctFourthCam` (`EctMaxCam = 4`).
- Удалены создание free-fly камеры в конструкторе, её особый путь в `UpdateCL` (облёт с направлением в центр машины), копирование позы из `EctFourthCam` в `OnCameraChange`, ветки движения мышью/зумом в `OnMouseMove` и `OnKeyboardPress`, а также `free_step` у `ZoomCamera`.
- `kCAM_3` теперь переключает только `EctThridCam ↔ EctFourthCam`.
- `ThirdPersonCamera` больше не исключает пятую камеру.
- Старые сейвы с `CameraView = 4` безопасно игнорируются: загрузка проверяет `CameraView < EctMaxCam` и оставляет прежний вид.
- Проверка: сборка не выполнялась. Нужно проверить `kCAM_3` (third ↔ fourth), зум и мышь в обеих свободных камерах, отсутствие ссылок на free-fly.
- Возвращена в этапе 181: пятая камера снова доступна по `kCAM_3`.

### Этап 175: ключи стрелка `gunner_*` вместо `driver_*`

- Ключи `[mounted_weapon_definition]` переименованы: `driver_place_bone` → `gunner_place_bone`, `driver_position` → `gunner_position`, `driver_direction` → `gunner_direction`, `driver_anim` → `gunner_anim`. Водительское место по-прежнему использует `driver_position`/`driver_direction` из `[car_definition]`, поэтому одинаковые имена больше не описывают разные сущности.
- Старые имена в турельной секции не читаются. Обновлены конфиги `veh_paz_u_02` и `veh_uaz_u_07_gun`; ключи водительского места в их `[car_definition]` не тронуты.
- Внутренние имена турели приведены к той же терминологии: `UpdateGunnerPlace()`, `HasGunnerPlace()`, `GunnerAnimation()`, `m_gunner_place_*`, `m_gunner_position`, `m_gunner_direction`, `m_gunner_anim`. Имена водительских анимаций `CCar` (`DriverAnimationType`, `m_driver_anim_type`) не менялись — они относятся к сиденью.
- Проверка: сборка не выполнялась. Нужно сесть за турель UAZ/PAZ — модель на месте стрелка, анимации и камера работают как раньше; в логе предупреждение о неизвестном цикле ссылается на `gunner_anim`.

### Этап 176: сглаживание громкости пространственных голосов

- Причина щелчков на переходах `idle`/`decel` ↔ `engine`: у пространственного моно-голоса громкость забирается из параметра слота внутрь `Snd_SpatialLocate` и применяется в `Snd_SpatialPan` одной константой на весь блок микшера. Кроссфейды двигателя меняют цель за 40–200 мс, то есть 2–9 блоков, поэтому амплитуда скачет на каждой границе блока и звучит как щелчок/циппер. При растянутых до секунд переходах шаг на блок становится неслышимым, а при одном звуке двигателя диапазон громкости слишком мал, чтобы это проявилось.
- Исправление: `Snd_SpatialPan` интерполирует аттенюацию (вместе с громкостью голоса) по сэмплам от значения прошлого блока к текущему, так же как это уже делает HRTF-путь. Заодно сглаживаются шаги дистанции до источника; панорама и раньше сглаживалась отдельно, а ступеньки `DSP_MixBufferPanning` для не-space голосов остались как были.
- Первый блок после создания эффекта по-прежнему берёт целевую аттенюацию, поэтому атака one-shot'ов (выстрелы, шаги, удары) не меняется.
- Проверка: сборка не выполнялась. Нужно на машине с отдельными `idle_sound`/`decel_sound` резко нажимать и отпускать газ и убедиться, что щелчки на переходах пропали; как A/B включить `snd_hrtf on` — там сглаживание уже было, и разница должна исчезнуть. Заодно проверить, что приближение/удаление к источнику не даёт ступенек по громкости.

### Этап 177: петли decel/heavy/limiter не останавливаются на нуле

- `snd_engine_decel`, `snd_engine_heavy` и `snd_limiter` больше не вызывают `stop_deffered` при нулевой целевой громкости: петли остаются в `Playing` и получают `set_volume(0)`, как уже сделано для `snd_engine`. `StopSounds()` при выключении двигателя по-прежнему останавливает их все.
- Причина: после остановки петли следующее включение играло её с нулевой фазы и сразу с полной громкостью. Это второй, более редкий щелчок — на возврате `decel` после сброса газа и на первом срабатывании `limiter`. К тому же `snd_engine_decel` и `snd_engine_heavy` и так принудительно запускаются в начале `UpdateDrive()`, поэтому `stop_deffered` каждый кадр заново запускал их затухание.
- Проверка: сборка не выполнялась. Нужно резко сбросить газ и снова нажать, а также дождаться срабатывания `limiter` — щелчков на возврате петель быть не должно.

### Этап 178: одна рука на руле при переключении передачи

- Одновременно «отлучена» от обода может быть только одна рука — либо перехватывающая, либо на рычаге. Раньше переключение разрешало второй руке перехватывать, и в этот момент на руле не оставалось ни одной руки.
- Рука уходит к рычагу только когда вторая стоит на хвате и её фаза уже совпадает с положением руля, то есть в начале или в конце пути перехвата, а не в воздухе посередине. Если переключение нажали в середине перехвата, анимация рычага ждёт у обода; если окно переключения закончилось раньше, чем вторая рука села на хват, поездка к рычагу пропускается целиком, без дёрганья туда-обратно. Передача при этом всё равно переключается — анимация руки косметическая.
- Если на рычаг уходит та же рука, что перехватывала (в повороте это нижняя), она отрывается от обода прямо из своей текущей позы, без возврата в домашний хват. Такой уход не считается «замороженным хватом» второй руки, поэтому не вызывает досрочного возврата с рычага.
- Пока рука на рычаге, кисть на руле удерживает тот хват, с которым осталась: её фаза не следует за углом руля, поэтому рука остаётся на ободе, а не проворачивается вместе с ним и не перекручивается. Раньше в этом месте она замирала в домашнем хвате и уходила в перекрут к возврату второй руки.
- Если за время удержания рычага руль ушёл настолько, что удерживаемый хват начал бы перекручивать кисть, рука с рычага возвращается досрочно. Как только она снова на ободе, вторая рука продолжает перехват. На практике в активном повороте рука касается рычага коротко и возвращается, как только рулю снова нужна вторая рука.
- Одна поездка на одно удержание передачи. Раньше после досрочного возврата удерживаемая передача в следующем кадре запускала поездку заново, и рука дрожала между рулём и рычагом. Теперь повторный старт возможен только после нового нажатия, когда переключение уже отпущено.
- Возврат руки с рычага по-прежнему садится на хват, соответствующий повёрнутому рулю (когда рычаг — нижняя рука), а поза пальцев и локтя на рычаге не меняется.
- Проверка: сборка не выполнялась. Нужно проверить: начать перехват и в его середине нажать переключение — рука не должна дёргаться между рулём и рычагом, на руле не должно оставаться ноль рук; переключаться в повороте в обе стороны — рука с рычага возвращается, как только руль требует второй руки; короткое переключение в повороте — поездка к рычагу может быть пропущена, передача меняется; обычное переключение на прямом руле и на полном замке — анимация рычага как раньше. Для диагностики включить `driver_hands_gear_debug`: в лог пишутся `wait for the wheel hand`, `cancel`, досрочный `return` и не более одного `start` на нажатие.

### Этап 179: стоп-сигналы на ручнике и при засыпании машины

- Стоп-сигналы мигали в момент отпускания газа при поднятом ручнике: отпускание газа обнуляло тормозной момент на колёсах раньше, чем физический шаг заново применял ручник, а отрисовка успевала прочитать нулевой момент. Теперь состояние тормозов запоминается после применения ручника и используется для огней, приборов и звука отпускания тормоза, поэтому промежуточный кадр больше не гасит стоп-сигналы.
- У пустой заведённой машины на ручнике стоп-сигналы гасли, когда кузов засыпал: огни обновляются вместе с кадром машины, а у спящего объекта кадров больше нет. Теперь ручник зажигает стоп-сигналы сразу при постановке, без задержки на дребезг, а перед засыпанием сохраняется последнее состояние огней.
- Задержка включения для обычной педали тормоза (около 0.1 с) сохранена: она не даёт огням мигать на коротком нажатии. Ручник — это удержанный запрос, поэтому он показывает стоп-сигналы немедленно.
- Приборы тормозного давления по-прежнему требуют фактического тормозного момента на колёсах, поэтому полноприводная машина с газом и тормозом не показывает торможение, как и раньше.
- Проверка: сборка не выполнялась. Нужно проверить на заведённой машине: поднять ручник и отпустить газ — стоп-сигналы не мигают; выйти из машины с поднятым ручником и дождаться засыпания физики — огни остаются включёнными; опустить ручник — гаснут; обычное нажатие педали тормоза по-прежнему включает огни с небольшой задержкой и не мигает на коротком нажатии.

### Этап 180: поворот модели первого лица вслед за боковым поворотом камеры

- В `[m_car_base]` (`vehicles.ltx`) добавлен `driver_first_person_escape_angle` — порог бокового поворота камеры первого лица в градусах, общий для водителя и пассажиров. `0` (по умолчанию) отключает доворот.
- Угол считается по фактическому направлению взгляда камеры в системе текущего сиденья, а не по углу руля. Когда модуль угла превышает порог, тело доворачивается в ту же сторону вокруг оси сиденья.
- Модель поворачивается только на превышение угла, а не на весь угол камеры. Поэтому в момент пересечения порога поворот начинается с нуля без рывка, а относительный угол между камерой и моделью не превышает заданного значения.
- По умолчанию отдельная модель рук водителя поворачивается целиком вместе с телом. `driver_first_person_escape_keep_grip = true` оставляет кисти на руле или рычаге при повороте плеч; см. [пример настройки](transport-cars-ext-spec.md#поворот-головы-в-салоне) и этап 215.
- `driver_first_person_escape_keep_legs = true` ограничивает поворот верхней частью тела на водительском и всех пассажирских местах; см. этап 216.
- Поворот виден только у локального игрока из салона в первом лице. В третьем лице, на месте стрелка, у удалённых игроков и после выхода из машины модель не доворачивается.
- Поворот применяется только на отрисовку; игровая позиция актёра, посадка, физика, скрипты и сохранение остаются на сиденье.
- Проверка: сборка не выполнялась. Нужно в первом лице повернуть камеру влево и вправо до заданного угла: до порога модель стоит, после — плавно доворачивается вслед за камерой, не смещаясь с сиденья; при возврате камеры возвращается; в третьем лице и после выхода не повёрнута; при `driver_first_person_escape_angle = 0` поведение прежнее.

### Этап 181: возврат фиксированной камеры `EctFiveCam`

- Пятая камера, ошибочно удалённая вместе с неиспользуемым кодом в этапе 174, возвращена. `kCAM_3` снова переключает три вида: третий → четвёртый → пятый → третий.
- Пятая камера запоминает точку, в которой находилась четвёртая при переключении, и остаётся в ней. Каждый кадр она только поворачивается в сторону центра машины, поэтому машина уезжает, а камера следит за ней из неподвижной точки.
- Орбитальное обновление третьего лица и ограничения по земле/воде для неё не выполняются: позиция не должна следовать за машиной. Турельная привязка точки обзора на неё не действует.
- Поза (позиция, направление, FOV, углы) копируется из четвёртой камеры при входе в пятый вид; при возврате на четвёртый вид его состояние сохраняется. Если пятый вид загружается сразу из сейва, когда четвёртая камера ещё не рассчитала мировую точку, берётся её локальная позиция из конфига машины.
- Свободное перемещение точки возвращено вместе с камерой: мышь двигает точку вбок и вверх/вниз (скорость зависит от расстояния до машины), WASD/стрелки — вдоль взгляда и вбок, колесо и клавиши зума — вдоль направления взгляда. После смещения камера продолжает доворачиваться на центр машины, поэтому точка остаётся там, куда её увели.
- Камера отладочная: `FifthCameraEnabled` включён в Debug/RelWithDebInfo и выключен при `MASTER_GOLD` (Release/Shipping). В Release она не создаётся, `cam_3` переключает только третий ↔ четвёртый, а сохранённый пятый вид (`CameraView = 4`) при загрузке приводится к четвёртому.
- Проверка: сборка не выполнялась. В Debug/RelWithDebInfo нажать `cam_3` трижды (третий → четвёртый → пятый): камера остаётся в точке, где был четвёртый вид, и следит за машиной при движении; мышью, WASD/стрелками и колесом точка свободно смещается и продолжает следить; следующее нажатие возвращает третий вид; при загрузке сейва с `CameraView = 4` включается пятая камера; в первом лице и на турели поведение не меняется. В Release проверить, что третье нажатие не включает пятый вид, а старый сейв с `CameraView = 4` открывается на четвёртом.

### Этап 182: несколько вариантов `transmission_switch`

- Ключ `transmission_switch` в `[car_sound]` теперь принимает либо один путь, как раньше, либо список путей через запятую.
- Пробелы вокруг элементов списка обрезаются, пустые элементы пропускаются. Один путь без запятых загружается как единственный вариант, поэтому старые конфиги менять не нужно.
- Если у элемента списка нет папки, он наследует папку первого элемента: `transmission_switch = car\gear1, gear2, gear3` ищет все три файла в `sounds\car\`. Именно так оформлены списки в аддоне машин, и раньше второй и третий варианты искались в корне `sounds` и не находились (в лог шло `Can't find sound`).
- Все варианты загружаются при инициализации звука машины. При каждом переключении передачи выбирается случайный вариант; приоритет отдаётся тому, который сейчас не играет, чтобы частая смена передач запускала новый сэмпл, а не перезапускала старый. Если играют все варианты, новый звук не стартует.
- Случайное изменение частоты (`0.93..1.07`) сохраняется для каждого проигрывания.
- При уничтожении звука список очищается, поэтому после респавна машины звуки загружаются заново.
- Проверка: сборка не выполнялась. Указать в `transmission_switch` два-три разных файла через запятую и несколько раз переключить передачу — должны звучать разные варианты, в логе не должно быть `Can't find sound`; оставить один путь — поведение прежнее.

### Этап 183: рычаг КПП входит в передачу после выбора канавки

- Раньше при переходе в заднюю передачу (и обратно на первую) рычаг сначала уходил по X в `gear_reverse_angle_x` (или `gear_drive_angle_x`) и только потом вбок в `gear_right_angle` / `gear_left_angle`. Передача визуально включалась в средней канавке и после этого уезжала вбок. Причина — движение по X всегда имело приоритет над Z, в том числе на этапе входа в целевую передачу.
- Теперь во время переключения рычаг выходит из текущей канавки по X к нейтральной линии и уезжает вбок в целевую канавку; после окончания переключения сначала выравнивается канавка (Z), и только затем рычаг вдвигается в передачу (X). Если канавка не меняется (`1↔2`, `3↔4`), рычаг выходит на нейтраль и возвращается в передачу по X.
- Вход в передачу по X выполняется только при уже совпавшей канавке. Иначе рычаг начинал входить, на следующем кадре снова «выдёргивался» к нейтрали и дёргался между нейтралью и передачей; теперь такого самовозбуждения нет, а при коротком `transmission_switch_delay` (nitro) канавка всё равно доводится до конца до входа в передачу.
- Автоматический рычаг (`gear_manual = false`) по-прежнему ходит только по X: его канавка удерживается равной текущей, чтобы H-схема не задерживала переключение.
- Промежуточная остановка в `gear_middle_angle` больше не нужна: боковой ход в целевую канавку и так проходит через середину.
- Проверка: сборка не выполнялась. На машине с `gear_manual = true` переключить `1→R→1`, `2→R→2`, `3→R→3`, `R→3/4` — рычаг сначала уходит вбок в нужную канавку и только затем входит в передачу, как на обычных `1→2→3`; при коротком `transmission_switch_delay` (nitro) порядок сохраняется.

### Этап 184: отдельный whine для заднего хода

- Ключ `whine_reverse` удалён. Вместо него в `[car_sound]` добавлены `whine_reverse_sound` (путь к звуку заднего хода) и `whine_reverse_speed` (его собственный скейл частоты).
- Если задан только `whine_sound`, он проигрывается и вперёд, и назад. Если задан только `whine_reverse_sound`, он проигрывается только назад. Если заданы оба, вперёд играет `whine_sound`, назад — `whine_reverse_sound`.
- Частота каждого звука считается по скорости колёс с его собственным параметром: `whine_speed` для `whine_sound`, `whine_reverse_speed` для `whine_reverse_sound`. Если `whine_reverse_speed` не указан, берётся `whine_speed`.
- При смене направления второй звук глушится через отложенный стоп, поэтому вперёд и назад не звучат одновременно. Если `whine_reverse_sound` не указан, назад используется `whine_sound` (при его наличии).
- Старый ключ `whine_reverse` больше не читается: машины, у которых whine звучал только назад, должны перенести путь в `whine_reverse_sound` и убрать `whine_sound`.
- Проверка: сборка не выполнялась. На машине с двумя звуками проехать вперёд и назад — должны звучать разные файлы, у каждого свой темп; убрать `whine_sound` — вперёд тихо, назад звук есть; убрать `whine_reverse_sound` — звук один в обе стороны; при смене направления не должно быть наложения двух whine.

### Этап 185: пассажирские места

- В `[car_definition]` модели добавлены пассажирские места: `passenger_place_N` (имя кости, как `driver_place`), `passenger_position_N` / `passenger_direction_N` (смещение и поворот в градусах относительно кости, как у водителя) и `camera_pos_firsteye_passenger_N` (локальная позиция камеры первого лица, как `camera_pos_firsteye`). Номера могут идти с пропусками; лимит — шесть мест, лишние игнорируются с предупреждением.
- Отсутствующая кость пропускает только это место (`! [<секция>] passenger seat '...': bone '...' not found`), машина продолжает работать. Если `camera_pos_firsteye_passenger_N` не задана, берётся `camera_pos_firsteye` с предупреждением в лог. Без `passenger_place_*` поведение прежнее.
- Вход остаётся прежним по дверям, но место выбирается перед посадкой. Если машина осталась в виде от первого лица, выбирается ближайшее к точке входа место среди водительского и пассажирских (при равенстве — водительское); если машина была оставлена в третьем лице — всегда водительское. Это работает и у машин без дверей.
- Из первого лица на сиденье можно пересесть, наведя взгляд на кость другого места. Место выбирается в конусе 25° и на расстоянии до 4 м; берётся ближайшее к направлению взгляда. Пересадка срабатывает раньше двери, так что при наведении на дверь рядом с местом приоритет у места. Пересадка разрешена на любой скорости и сбрасывает газ, тормоз, руль и сигнал.
- На пассажирском месте `camera_pos_firsteye_passenger_N` задаёт вид первого лица; на турели остаётся существующая турельная камера, а после возврата с турели снова включается камера места. Третье лицо, орбита и пятая камера не меняются.
- При боковом взгляде пассажир использует тот же порог и ту же настройку посадки ног, что и водитель. Поворот отсчитывается от текущего пассажирского места; руки пассажира следуют за его торсом (этап 216).
- Анимация пассажира: ноги — `steering_legs_idle` из набора машины, торс и голова — обычные `m_torso_idle` / `m_head_idle` актёра. Старый набор с одним полнотельным idle проигрывается целиком, как и раньше. На турели пассажир использует существующую gunner-позу; после выхода возвращается на своё место, а не на водительское.
- Видимость: `hide_driver_first_person` скрывает всю модель и у пассажира. При `hide_driver_head_arms_first_person` у водителя скрываются голова и руки, у пассажира — только голова, руки остаются видимыми. В третьем лице и на турели действуют прежние правила.
- С пассажирского места недоступны двигатель, передачи, газ, тормоз, руль, нитро, сигнал и свет (`kENGINE`, `kBRAKE`, `kTRANSMISSION_*`, `kBOOST`, `kFWD`/`kBACK`, `kR_STRAFE`/`kL_STRAFE`, `kSIGNAL`, `kDROP`, `kTORCH`). Камеры, ночное зрение, выбор турели и стрельба работают. Управление машиной остаётся только у водителя.
- Подсказка «Пересесть» выводится существующим quick help при наведении на другое место в первом лице; клавиша берётся из `$$ACTION_USE$$`, как у дверей. Строка `car_seat_switch` добавлена в `ui_st_ixray.xml` для rus/eng/pol/ger/fra/ita/cze.
- Место сохраняется в клиентском состоянии машины (`CarSeatStateMagic`, 0 — водитель, 1..N — пассажир) и дополнительным чанком `CCar::seat_state`. Сейв на турели помнит место, с которого игрок на неё сел. Старые сейвы и сейвы без хвоста открываются на водительском месте. MP-синхронизация места добавлена этапом 192.
- Проверка: сборка не выполнялась. Нужно проверить: машину без пассажирских ключей (прежнее поведение); 1–2 места и пропуски в номерах; вход через переднюю, заднюю и боковые двери при первом виде машины (ближайшее место) и при третьем (водитель); выход с каждого места; пересадку по кругу водитель → пассажир → водитель без мигания камеры и модели; конус 25° и приоритет места над дверью; блокировку управления, сигнала и света у пассажира; турель с пассажирского места и возврат на него; матрицу видимости `hide_driver_first_person` × `hide_driver_head_arms_first_person`; анимацию ног/торса/головы и старый набор; сейв/загрузку на каждом месте и старый сейв.

### Этап 186: громкость whine по передаче и старт с подгазовкой

- В `[car_sound]` добавлен `whine_volume_decrease` (по умолчанию `true`). При включении громкость `whine_sound` умножается на `2 / передача`, где задний ход считается первой передачей: на первой и задней — ×2, на второй — ×1, на третьей — ×0.66 и далее. Множитель применяется после `whine_exterior_volume` и ограничения 0..4, перед `snd_volume`; итоговую громкость микшер всё равно ограничивает единицей. Отдельный `whine_reverse_sound` множитель не получает: он всегда играет со своей громкостью. Если `whine_reverse_sound` не задан и назад играет `whine_sound`, задний ход считается первой передачей. Частота не меняется. Значение `false` отключает множитель.
- В `[car_definition]` добавлен `rpm_start_factor` (по умолчанию `1.05`). Пока нажат газ (`fwp`/`bkp`), целевые обороты `calc_rpm` в `EngineDriveSpeed` не опускаются ниже `min_rpm × rpm_start_factor`; `m_current_rpm` по-прежнему плавно стремится к `calc_rpm` через `rpm_increment_factor`/`rpm_decrement_factor`, поэтому это не жёсткое ограничение. При отпущенном газе цель снова `min_rpm`. Значения ниже 1 цель не поднимают (эквивалент отключения); параметр ограничен 1..10, нечисловое значение сбрасывается на 1.05.
- Проверка: сборка не выполнялась. На машине с `whine_sound` проехать на 1-й, 2-й и 3-й передачах — громкость должна падать примерно вдвое на каждой следующей, задний ход звучит как первая; `whine_volume_decrease = false` — громкость как раньше. Стоя нажать газ: обороты должны плавно подняться чуть выше холостых, а не мгновенно прыгнуть; отпустить — вернуться к холостым; `rpm_start_factor = 1` — поведение прежнее.

### Этап 187: верхняя граница громкостных множителей и дамп звуков в `rs_car_info`

- Верхняя граница `0..1` из коммита `48849f8a37` поднята до `0..4` там, где значение может быть больше единицы по смыслу: `snd_volume`, громкость `whine_sound` (`vol`), `valve_switch_volume` вместе с итоговой громкостью клапана, `whine_exterior_volume`. Остальные ограничения (`engine_volume_scale`, `blower_vol`, `valve_volume_scale`, `engine_idle_volume`, `blower_volume_min`, `engine_state_scale_min`, `blower_sound_forward`, `sound_state_after_switch`) не менялись: их величины не превышают единицу по построению или являются долями, а не громкостью. Микшер по-прежнему ограничивает итоговую громкость слота диапазоном 0..1.
- `rs_car_info` выводит все звуки машины, которые играют прямо сейчас, с фактической громкостью и частотой из микшера. Строки идут в том же столбце, что и основная информация о машине: сразу после строки `fwp/bkp/brp` и до блоков колёс, каждый из которых сам выставляет свою колонку. Поэтому список всегда читается под данными о машине, независимо от числа активных колёс. Перечислены `snd_engine`, `snd_engine_start`, `snd_engine_stop`, `snd_gas`, `snd_brake_release`, `snd_valve`, `snd_turbo`, `snd_limiter`, `snd_idle`, `snd_engine_decel`, `snd_engine_heavy`, `snd_blower`, `snd_nitro`, `snd_nitro_start`, `snd_nitro_stop`, `snd_whine`, `snd_whine_reverse`, `snd_horn`, `snd_pop`, `snd_fire`, варианты `snd_transmission` и звуки дверей. Звуки колёс и шин на этом этапе не выводились; их вывод добавлен в этапе 198.
- Флаг `gear_switch_reverse` убран из вывода `rs_car_info`: он остаётся внутренним признаком смены направления в переключении и продолжает управлять звуком тяги и анимацией рычага, но больше не занимает строку в отладочной панели.
- Проверка: сборка не выполнялась. Включить `rs_car_info 1`, завести машину и проехать: под основной информацией о машине должен появиться список только реально играющих звуков, у каждого громкость 0..1 и частота; на стоянке с выключенным двигателем список пуст; при движении на первой передаче `snd_whine` звучит громче, чем на второй.

### Этап 188: выбор руки для перехвата по направлению обхода

- Причина «сломанной» правой руки в `veh_brdm_nogun`: `driver_hands_right_grip = 0.185, -0.01, -0.01`, то есть правая кисть на сантиметр ниже левой. Перехватывающая рука выбиралась по высоте хватов в нейтральном положении руля, поэтому при любой разнице по Y правая выбиралась на каждом повороте, в обе стороны. У пути перехвата каждой руки есть фиксированное направление обхода: правая идёт против часовой, левая — по часовой. Когда направление обхода совпадало с поворотом руля, рука шла по ободу вместе с рулём и кисть проворачивалась на лишний полный оборот: 240° пути плюс 155° поворота. Отсюда перекрут и поломка руки. Левая рука при таком выборе не использовалась, поэтому её хват «выше» и работал.
- Теперь рука выбирается по направлению обхода: при повороте берётся кисть, чьё собственное направление противоположно повороту руля, чтобы её путь гасил поворот, а не складывался с ним. Если кисть не может погасить поворот (оба хвата на одной половине обода), берётся та, что реально ниже в текущем положении руля; разница высот меньше примерно 6° считается равной, и тогда решает направление поворота.
- Конфиги не меняются: небольшие авторские смещения хватов (сантиметры) больше не переключают руку на каждый поворот. Полностью «неправильную» пару хватов на одной половине обода исправление не лечит: у обеих рук путь идёт в одну сторону, и в одном из поворотов перекрут останется.
- Проверка: сборка не выполнялась. На `veh_brdm_nogun` крутить руль влево и вправо за порог перехвата: перехватывает та рука, что идёт навстречу повороту (на левом повороте — левая, на правом — правая), кисть не проворачивается лишний раз и рука не ломается; на машинах с одинаковыми хватами (`veh_gaz24` и другие) поведение прежнее; проверить перехват с полным замком и обратный ход, а также переключение передачи в повороте.

### Этап 189: залипший полный оборот предплечья

- Причина «оставшейся перекрученной» руки, которую лог показал уже после исправления выбора руки: у предплечья есть накопитель угла скручивания между кадрами. Он нужен, чтобы кисть не разворачивалась в обратную сторону при переходе через ±180°, но сам по себе не ограничен. Если кисть за перехват или за переключение передачи проходит больше половины оборота и возвращается, накопитель может осесть на ±360°, а доля предплечья (по умолчанию 0.2) превращается в постоянный ролл около ±72°. Рука остаётся перекрученной до конца поездки.
- Накопитель теперь ограничен теми же ±180°, что и сам угол скручивания кисти. Непрерывность через ±180° сохраняется: значения внутри диапазона считаются как раньше, а всё, что вышло за половину оборота, срезается к границе, поэтому лишний полный оборот больше не залипает.
- Проверка: сборка не выполнялась. На `veh_brdm_nogun` покрутить руль за полный замок в обе стороны и параллельно переключать передачи: после возврата руля в центр обе кисти должны стоять ровно, предплечье не остаётся вывернутым; повторить с перехватом на полном замке и с передачей в повороте.

### Этап 190: подсказка двери из салона от первого лица

- Причина: пока актёр в машине, `CActor::UpdateCL()` очищает `m_sDefaultObjAction` в ветке «действия машины недоступны с водительского и пассажирского места», поэтому из салона не было подсказки двери. Прежняя версия показывала `car_character_use` при любом взгляде на машину в пределах `PICKUP_DISTANCE` и не проверяла флаги, из-за чего подсказка работала плохо и была убрана.
- Теперь seated quick help сначала проверяет пересадку (у неё приоритет, как и в `CCar::Use()`), а затем — наведение на дверь. Если игрок в первом лице смотрит на дверь, которую действительно можно начать открывать изнутри, выводится `car_character_use` («Открыть дверь»).
- Подсказка выставляется только когда: активна первая камера, актёр находится на месте, турель не активна; под прицелом обычная дверь (не багажник и не рекурсивная цепь); у двери нет `non_enterable` (изнутри `CCar::Use()` отказывает таким дверям; `non_exitable` саму дверь не блокирует); дверь в состоянии `closed`/`closing` и проходит `CanStartOpening()` (свободна её `exclusive_group`). Уже открытая, открывающаяся и сломанная дверь не подсвечиваются, потому что `Use()` в этих состояниях закрывает её или ничего не делает. `broken_door_handle` открытию изнутри не мешает: `SDoor::Use()` разрешает его при наличии владельца машины.
- Проверка только читает кость и состояние двери. `GetNearestDoor()` для неё не используется: он запускает скриптовый колбэк багажника и старт/продолжение рекурсивной цепи, а подсказка не должна выполнять действия.
- Проверка: сборка не выполнялась. Сесть в машину и включить первый вид: навести на закрытую боковую дверь со свободной группой — появляется «Открыть дверь»; навести на багажник, капот или дверь с `non_enterable` — подсказки нет; при открытой, открывающейся или сломанной двери — нет; при взгляде на место пассажира приоритет у «Пересесть»; в третьем лице и на турели — нет; на машине с `exclusive_group` при уже открытой второй двери группы — нет.

### Этап 191: подсказка закрытия двери, стабильность подсказки и `rs_car_cam_angle`

- Мигание «Открыть дверь» было гонкой: `CActor::UpdateCL()` (поток кадра) выставлял строку, а `CActor::shedule_Update()` (GameThread) перезаписывал `m_sDefaultObjAction` в ветке «актёр в машине». HUD читает строку в `seqRender`, поэтому при рассинхроне кадров подсказка пропадала на один кадр. Вторая причина — `ObjectWeLookingAt()`: HUD-луч иногда попадал в коллизию машины, в которой сидит игрок, и объект подсказки на кадр менялся, а `RenderQuickInfos()` из-за этого сбрасывал анимацию строки. Теперь из салона подсказку пишет только `UpdateCL`, `shedule_Update` больше не трогает строку, а для занятой машины `m_pObjectWeLookingAt` обнуляется в ветке `LookingAtOccupiedCar`, поэтому identity подсказки не скачет.
- `CanOpenDoorFromInside()` заменён на `CCar::GetInsideDoorAction()` с результатом `None`/`Open`/`Close`. `closed`/`closing` дают `Open` только при `CanStartOpening()`; `opened`/`opening` дают `Close`; `broken`, багажник, рекурсивные двери и `non_enterable` — `None`. Логика остаётся read-only: `GetNearestDoor()` не вызывается.
- В quick help добавлена отдельная строка `car_door_close` для уже открытой или открывающейся двери; открытая дверь больше не показывает «Открыть дверь» — ни из салона, ни снаружи. Снаружи подсказка тоже идёт через `GetOutsideDoorAction()`: закрытая дверь даёт `Open`, открытая или открывающаяся — `Close`, сломанная дверь и дверь, которую `Use()` не примет снаружи (`non_exitable` без `non_enterable`), не подсвечиваются. Для рекурсивной цепи состояние берётся по всей цепи (`AreRecursiveDoorsOpened()`), потому что любое её звено переключает всю цепь. `IsDoorInSight()` осталась геометрической проверкой, но для подсказки больше не используется.
- Локализация: `car_door_close` добавлен в `gamedata/configs/text/*/ui_st_screen.xml` для всех восьми языков. В наборах `gamedata_cs`/`gamedata_coc` (`ui_st_screen.xml`, eng/rus) и `gamedata_soc` (`string_table_level_tips.xml`, eng/rus) не было и `car_seat_switch`, поэтому туда добавлены обе строки; `car_seat_switch` также добавлен в `spa`.
- Добавлена консольная команда `rs_car_cam_angle` (0..90, по умолчанию 6.5) только под `#ifndef MASTER_GOLD`. Она управляет автодоворотом третьей камеры: `deg2rad(90 * powf(rs_car_cam_angle / 90, 1 / m_camera_angle_factor))`. В Release/Shipping команды нет.
- В кабине (первое лицо, без demo-камеры) ближняя плоскость отсечения опускается до `camera_near_firsteye` из `[car_definition]` (по умолчанию 0.05, диапазон 0.01..0.2), чтобы крыша и стойки у головы не обрезались. Значение `cam_viewport_near` при этом не меняется и возвращается при смене камеры, выходе из машины или её удалении; если в консоли задано меньшее значение, действует оно.
- Пока актёр в машине, дождевое намокание и капли на руках и оружии в HUD не накапливаются и постепенно высыхают: укрытие по ROS не видит кабину машины. При выходе из машины или её удалении намокание снова зависит от неба над головой.
- На R4 салоны машин защищены от дождя: машина, в которой сидит актёр, и до 8 ближайших машин, которые актёр видит (его зрение, Feel::Vision, теперь замечает и пустые машины). Список обновляется каждый кадр; машина, которую актёр не видит, не защищена, и её салон под дождём мокнет. В карту укрытия от дождя машины не рисуются: иначе земля под капотом и порогами оставалась сухой.
- Шейдер дождя не мочит поверхности внутри объёма салона каждой машины из этого списка, если они повёрнуты к центру салона. Внешняя обшивка, крыша и стойки снаружи смотрят от центра и мокнут, поэтому прямоугольный объём не оставляет сухих полос на кузове. Граница объёма не режет влажность резкой линией: сухость плавно сходит на нет за 0.15 м снаружи объёма, так что переход на приборке, полу и обивках виден градиентом. Затухание идёт только наружу (внутри объёма поверхности сухие целиком), и 0.15 м меньше зазора 0.25 м под нижней гранью, поэтому земля под машиной не подсыхает. Ключи `[car_definition]` в координатах модели: `rain_cabin_min` / `rain_cabin_max` — объём (по умолчанию ширина модели без 0.15 м с каждого бока, по высоте от 0.25 м над низом модели до крыши, чтобы земля под машиной оставалась снаружи и мокла, по длине от 1.4 м позади до 0.8 м впереди `camera_pos_firsteye`); `rain_cabin_center` — центр (по умолчанию `camera_pos_firsteye`; центр габаритного бокса не годится, у скелетной модели он может оказаться выше крыши). Если капот или наружные двери остаются сухими или салон мокнет у краёв, подправить эти ключи. Террейн внутри объёма не сушится в любом случае. Через открытую дверь косой дождь может попадать внутрь. Шейдеры салона синхронизированы во всех четырёх пакетах: `vehicle_cabin.hlsli` добавлен в `gamedata_coc`, `gamedata_cs` и `gamedata_soc`, а `common_decl.hlsli`, `rain_render.cs.hlsl`, `deffer_base.ps.hlsl` и `deffer_detail.vs.hlsl` совпадают с `gamedata` во всех трёх наборах; движок менять не требуется.
- Трава и кусты больше не прорастают сквозь салон машин из того же списка (своя и до 8 видимых актёру). Отсечение включается только в первом лице в кабине (камера `EctFirstCam` без demo-камеры): в третьем лице, пешком и в demo-камере кусты и трава не режутся, чтобы снаружи не было видно ни проплешины под машиной, ни исчезающих кустов. Сухость салона от дождя от камеры не зависит. Видимая трава отсекается попиксельно: пиксель не рисуется, если его точка попадает в объём `rain_cabin_min` / `rain_cabin_max` по горизонтали и ниже его верха, поэтому край проплешины идёт ровно по кабине, а не по целым пучкам. Нижняя граница для травы не проверяется, потому что корни лежат на земле или ниже неё на склоне. В тенях по-прежнему отбрасывается весь пучок, корень которого попал в объём: у теневого прохода нет мировой позиции пикселя. У деревьев и кустов уровня отбрасываются пиксели внутри объёма салона только той машины, в которой сидит актёр: куст, в который заехала машина, не виден изнутри. Для остальных машин кусты не отсекаются, иначе они мигали бы, когда машина входит в список видимых и выходит из него; тени кустов в салоне остаются. Под капотом и в багажнике, вне объёма по длине, трава по-прежнему только приминается.
- Проверка: сборка не выполнялась. Из салона в первом лице навести на закрытую дверь — «Открыть дверь» не мигает и не пропадает при повороте камеры; открыть дверь — та же дверь показывает «Закрыть дверь», повторное использование закрывает её; снаружи навести на закрытую дверь — «Открыть дверь», на открытую или открывающуюся — «Закрыть дверь», на сломанную — подсказки нет; сломанная дверь и багажник не подсвечиваются; проверить все языки на отсутствие `?` вместо букв; в Release убедиться, что `rs_car_cam_angle` отсутствует в `help`, а в Debug/RelWithDebInfo меняет скорость доворота третьей камеры без перезагрузки.

### Этап 192: синхронизация места пассажира в MP

- Место передаётся одним байтом: `0` — водитель, `1..6` — пассажирские места в порядке разбора ключей `seats*`. Внутри машины водитель — `CCar::DriverSeat` (`-1`), пассажиры — `0..N-1`. В `CSE_ALifeCar` добавлены `Seat` и `MaxSeatIndex = 6`; сервер хранит только индекс и отбрасывает значения вне `0..MaxSeatIndex`.
- Канал «владелец → сервер» вынесен в отдельное игровое событие `GAME_EVENT_MP_CAR_SEAT` по образцу `GAME_EVENT_MP_CAR_INPUT`: `CCar::NotifyServerSeat()` отправляет `ID машины + u8 места` на локальном входе (`attach_Actor`) и в `SwitchSeat()`. На приёме места событие не отправляется, поэтому эха нет. Обработчик `FreeMP/game_sv_freemp.cpp` находит машину и вызывает `CCar::ApplyReportedSeat()`. `CCar::net_Export`/`net_Import` снова пустые: `M_CL_UPDATE` читается через `net_Import` с контролем размера чанка (`BEER`), и лишний байт ломал бы общий формат объекта.
- Канал «сервер → клиенты» — `u8` места между передачей и позициями физики в `SyncWrite`/`SyncRead`. Серверная сущность получает значение в `CCar::shedule_Update()` рядом с `o_Position`/`o_Angle`, поэтому `CSE_ALifeCar::SyncWrite()` в рассылке всегда несёт актуальное место; клиент читает его в `CCar::SyncRead()` до прикрепления актёра и передаёт через `m_pending_seat`/`ApplySeat()`.
- `CCar::ApplySeat()` вынесен из `SwitchSeat()`: он проверяет индекс по `m_passenger_seats` и переносит тело уже прикреплённого актёра. `SwitchSeat()` дополнительно сбрасывает ввод (`ReleaseInput()`); сетевой путь вызывает `ApplySeat()` без сброса, чтобы не рвать локальное управление. Серверная копия без актёра хранит только индекс, клиент с актёром откатывает недоступное место на водительское.
- При активной турели место запоминается, а перенос тела откладывается до `UpdateGunnerState()`. При смене или потере владельца используется `CActor::detach_Vehicle()`, чтобы очистить `m_holder` у старого актёра, а не только у машины. Пустая машина сбрасывается на водительское место, чтобы следующий вход не унаследовал чужое.
- Сервер не проверяет, что событие места прислал именно владелец машины, и не сверяет место с физикой/костями: это принимается как технический долг MP-слоя, как и остальные поля `Sync*`. Валидация владельца добавлена в этапе 193.
- Проверка: сборка не выполнялась. В FreeMP два клиента: посадить второго игрока на пассажирское место — он виден на нём у обоих; пересадить водителя на пассажирское и обратно — место и анимация меняются без мигания; у пассажира нет управления, сигнала и света; посадка на турель с пассажирского места и возврат на него; выход и повторный вход не оставляют прежнее место; машина без пассажирских ключей всегда даёт водительское место. Проверить, что пакет не ломается: в логе нет `BEER`.

### Этап 193: синхронизация состояния машины в MP

- Канал «владелец → сервер»: `GAME_EVENT_MP_CAR_STATE` (`ID машины + место + двигатель + свет + передача + здоровье + топливо + двери + колёса`). Клиент, в котором сидит игрок (`IsMyCar()`), отправляет его из `shedule_Update()` через `ReportServerState()` не чаще раза в 200 мс; первая отправка уходит на первом же тике после входа. Место продублировано в этом событии, чтобы периодический отчёт восстанавливал занятость после потери `GAME_EVENT_MP_CAR_SEAT`.
- Сервер принимает `GAME_EVENT_MP_CAR_INPUT`, `..._SEAT` и `..._STATE` только от текущего владельца: `CSE_ALifeCar::Owner` сверяется с актёром клиента-отправителя. Чужой клиент не может перезаписать занятую машину; пустая машина принимает отчёт (вход в неё разрешён), а выход `0xFF` принимается только от владельца. Это закрывает технический долг этапа 192.
- Сервер хранит отчёт в runtime `CCar` (`m_net_owner`, `ApplyReportedState()`/`ApplyReportedSeat()`) и сразу же в `CSE_ALifeCar`: `Owner`, `Engine`, `Light`, `Transmission`, `Seat`, `health`, `fuel`, `door_states`, `wheel_states`. Для listen-хоста, который сам сидит за рулём, `shedule_Update()` продолжает публиковать поля напрямую из runtime.
- «Сервер → клиенты»: `CSE_ALifeCar::SyncWrite()` (формат B) после места пишет `float health`, `float fuel`, число дверей и пары `u8 state + float health`, число колёс и `float health`. `CCar::SyncRead()` читает эти поля всегда, чтобы не сбить разбор, но применяет только при `!IsMyCar()`: здоровье — через `SetfHealth()` при изменении больше 0.001, топливо — напрямую, двери и колёса — `RestoreNetState()` только при реальном изменении состояния или здоровья. При несовпадении числа дверей или колёс (другая модель) состояние не применяется.
- `CCar::net_Spawn()` подхватывает `co->Owner` в `m_net_owner`, иначе первый `shedule_Update()` на серверном runtime затёр бы владельца, пришедшего в сущности. `detach_Actor()` на клиенте отправляет `NotifyServerExit()` (`0xFF`), на сервере сбрасывает `m_net_owner`; выход удалённого клиента очищает владельца обработчиком события места. `net_Export`/`net_Import` по-прежнему пустые: канал `M_CL_UPDATE` не расширялся.
- Размер чанка `SyncWrite` (формат B): `24 + 5·D + 4·W + 16·N` байт, где `D` — двери, `W` — колёса, `N` — элементы `StateVec`. Для типовой машины (3–6 дверей, 4–8 колёс) это 60–90 байт, для самого насыщенного конфига карпака (BRDM: 9 дверей, 8 колёс) — около 100 байт. `StateVec` в FreeMP остаётся пустым: клиент отправляет `M_CL_UPDATE` только для управляемого объекта через `net_Export`, а не через `SyncWrite`, и сервер не получает формат A; поэтому практический худший случай далеко от лимита 255. Перед добавлением следующих полей лимит надо пересчитывать.
- Ограничения: dedicated-сервер не рассылает `M_UPDATE_OBJECTS` (`SendUpdatePacketsToAll()` выходит без `GetServerClient()`), поэтому синхронизация рассчитана на listen-сервер; listen-хост исключён из рассылки и не применяет `SyncRead()` к чужим машинам; состояние приходит с частотой рассылки объектов и не интерполируется; поздний вход получает текущий снимок из следующей рассылки; багажник, оружие/турели, боезапас и занятость в `Sync*` не входят; порядок дверей и колёс предполагается одинаковым у одной модели.
- Проверка: сборка не выполнялась. В FreeMP два клиента: завести машину, включить свет, переключить передачу, повредить дверь и колесо, израсходовать топливо — второй клиент видит те же значения без мигания и без отката к прежним; пассажир не может завести машину, включить свет или переключить передачу; чужой клиент не может занять занятую машину и не перезаписывает её состояние; после выхода владельца машина пуста и следующий вход начинается с водительского места; на клиенте с другим набором дверей/колёс состояние машины не применяется и нет падений; в логе нет `BEER`, `R_ASSERT` и `VERIFY`.

### Этап 194: следы и партиклы колеса под центром коллизионного шейпа

- Раньше старт пробы земли и точка следов/партиклов колеса брались из центра кости (`element->XFORM().c`). Если коллизионный шейп колеса смещён относительно кости, след уезжал вместе с костью.
- Центр bounding box шейпа (`element->get_Box`) не подошёл: в игре точка оказывалась не под колесом, а далеко от машины, поэтому при пробуксовке след уезжал в случайное место.
- `element->mass_Center()` (`dBodyGetPosition`) для этой цели тоже не годится: это опорная точка тела, которая для колеса выставляется из `bone_data.get_center_of_mass()`, а в машинах переопределяется ключом `bind_mass_pos`. Если центр массы задан не по центру колеса, точка следов и пробы уезжает вместе с ним. Физика при этом остаётся верной — смещение центра масс хранится в тензоре масс, — но для эффектов нужен центр формы, а не центр масс.
- Итог: центр коллизионного шейпа берётся в пространстве кости (`box.m_translate`, `sphere.P`, `cylinder.m_center`) и переводится текущей мировой матрицей элемента/кости (`element->XFORM()`). Это не зависит ни от смещения шейпа относительно кости, ни от `bind_mass_pos`. Если у кости нет физического шейпа, используется центр кости.
- Проба земли и точка касания для следов и партиклов используют этот же центр. Проба земли кэшируется на физический шаг, поэтому на шаг приходится один рейкаст на колесо. Позиционирование loop-звуков поверхности не менялось: `UpdateSounds()` каждый кадр ставит их в центр кости.
- Проверка: сборка не выполнялась. На машине с заметно смещённым шейпом колеса и/или с `bind_mass_pos` не по центру проехать по грунту/траве и пробуксовать — след идёт по центру покрышки, партиклы под колесом, точка не улетает от машины; на машине с совпадающими костью, шейпом и центром масс поведение не меняется; звук поверхности не смещается.

### Этап 195: выбор idle торса пассажира

- В `[animations]` добавлен `passenger_animation_type` (по умолчанию `0, 0`). Значение `N` выбирает клип `norm_torso_<N>_idle_0`, а `N, V` — `norm_torso_<N>_idle_<V>`: `0` — `norm_torso_0_idle_0`, `5, 1` — `norm_torso_5_idle_1`. Тип `0..13`, вариант `0..1`; старый одиночный `N` равнозначен `N, 0`. Нумерация идёт по числу в имени клипа, а не по индексу массива `m_torso` (там `m_torso[0]` соответствует `_1`, поэтому использовать его нельзя).
- Ключ меняет только торс пассажира. Ноги по-прежнему берутся из `steering_legs_idle` набора машины, голова — `head_idle_0`; руль у пассажира не анимируется.
- `CCar::LoadVisualDefinitions()` читает ключ рядом с `driver_animation_type`. Значение разбирается строкой вручную, потому что `r_u16` — это `atoi`: на `5, 1` он вернул бы `5` и молча потерял вариант. Разбор принимает пробелы вокруг чисел и запятой, но требует, чтобы после пары не оставалось посторонних символов. Тип вне `0..13` (`SActorVehicleAnims::PASSENGER_TYPES_NUMBER`), вариант вне `0..1` (`SActorVehicleAnims::PASSENGER_VARIANTS_NUMBER`) и синтаксически неверная запись (`5, 2`, `5,`, `5 1`) дают `0, 0` и предупреждение в лог с исходным значением.
- `SActorVehicleAnims` один раз при создании набора актёра разрешает `norm_torso_<N>_idle_<V>` для всех `14 x 2` пар. `CActor::PlayPassengerVehicleIdle()` берёт запрошенную пару; если клипа нет — вариант `0` того же типа, затем `norm_torso_0_aim_0` и предупреждение один раз на машину, а не на каждый вызов.
- В текущем `stalker_animation.omf` (его используют визуалы игрока `stalker_hero_*.ogf`) оба варианта есть у типов `0..5` и `8..10`, у типа `6` есть только `_idle_1`, а `7` и `11..13` отсутствуют полностью; `_idle_2`/`_idle_3` в наборе нет. Поэтому `6, 1` играет `norm_torso_6_idle_1`, а `6, 0` уходит на `norm_torso_0_aim_0`.
- При `driver_animation_set = old` или отсутствии `steering_legs_idle` пассажир, как и раньше, получает полнотельный seat idle водителя, а `passenger_animation_type` игнорируется. Поза на турели не меняется: `ApplyGunnerPose()` по-прежнему строит базу `norm_idle_0` + `norm_torso_0_aim_0` + `head_idle_0` и накладывает `gunner_anim`.
- Проверка: сборка не выполнялась. Поставить `passenger_animation_type = 5, 1` — пассажир сидит с `norm_torso_5_idle_1`; `5` и `5, 0` дают `norm_torso_5_idle_0`; `6, 1` даёт `norm_torso_6_idle_1`; `6, 0`, `7` и `11..13` дают предупреждение и `norm_torso_0_aim_0`; `5, 2`, `5,` и `5 1` отклоняются с сообщением; старый набор игнорирует ключ; посадка/высадка, пересадка водитель↔пассажир, вход/выход с турели и заморозка/разморозка первого лица сохраняют выбранный торс; машина без `[animations]` использует `0, 0`.

### Этап 196: отладочная перезагрузка машины `rs_car_reload`

- Добавлена консольная команда `rs_car_reload` (single player, регистрация под `#ifndef MASTER_GOLD`). Она наводится на машину из камеры, перечитывает `system.ltx`/`vehicles.ltx` через `CCC_ReloadSystemLtx`, снимает свежее состояние серверной сущности через `net_Update`/`ClientSave`/`ClientReceive` и пересоздаёт машину с той же секцией, позицией, узлом и game-vertex.
- На новую серверную сущность копируются угол, здоровье, топливо, двигатель, свет, взрыв и его таймер, владелец, передача, место, `StateVec`, двери, колёса, `saved_bones` и PH-флаги. `flSpawnCopy` сбрасывается, `source_id` становится невалидным. `visual_name` и `startup_animation` не копируются, чтобы правка `visual` в модельном ltx применялась.
- Дети старой машины переспавниваются через `spawn_item` от новой машины, как в LA; активная `CExplosiveRocket` и отсутствующие онлайн-дети пропускаются. Старая машина уничтожается только после успешного спавна новой; при отказе спавна она остаётся целой, физика отключается лишь перед `DestroyObject()`.
- Сюжетные машины не пересоздаются: при `m_story_id != INVALID_STORY_ID` или непустом `m_script_story_ID` команда пишет отказ, потому что дубликат story id приводит к `R_ASSERT2` в реестре.
- Модельный ltx перечитывается на клиентском инстансе новой машины при `net_Spawn` по её id. Pending-id, а не глобальный флаг, не даёт перезагрузить user data чужой машине, если между спавном и появлением клиента другая машина переключилась онлайн.
- Проверка: сборка не выполнялась. Поправить параметр в `vehicles.ltx` или модельном ltx, навестись на машину и выполнить `rs_car_reload`: машина пересоздаётся с сохранением здоровья, топлива, дверей, колёс и состояния двигателя/света; дети остаются; правка `visual` применяется; сюжетная машина не пересоздаётся; при ошибке спавна старая машина остаётся на месте. Повторить при открытом багажнике, с пассажиром и с горящей/взорванной машиной.

### Этап 197: подсказки двери и места в салоне после загрузки сохранения

- Причина пропажи подсказок изнутри машины: виджет `quick_info` использует нециклическую анимацию `ui_btn_hint`, которая за одну секунду поднимает альфу текста с 0 до 255. HUD и этот виджет переживают загрузку сохранения (`CHUDManager::Load` переиспользует уже созданный `pUIGame`), а `CUIWindow::Update` не обновляет скрытых детей. Если загрузка сохранения или скрытие подсказки пришлось на середину проявления, альфа навсегда застревает на промежуточном значении: 0 выглядит как полностью пропавшая подсказка, промежуточное значение — как полупрозрачная.
- Снаружи машины анимация перезапускалась при смене объекта под прицелом, поэтому подсказки выглядели нормально. В салоне `ObjectWeLookingAt()` остаётся пустым, смена текста анимацию не перезапускала, и подсказки двери (`car_character_use`, `car_door_close`) и пересадки (`car_seat_switch`) оставались невидимыми до смены объекта.
- Исправление в `RenderQuickInfos`: проявление перезапускается для новой подсказки (первая подсказка, смена исходной строки, смена объекта под прицелом). Если та же подсказка остаётся на экране, но анимация уже закончилась, а альфа так и не дошла до 255 (HUD не успел обновить последний кадр из-за загрузки или диалога), альфа сразу доводится до 255, чтобы подсказка не оставалась навсегда тусклой. Повторный показ той же подсказки без смены текста анимацию не перезапускает, поэтому подсказка не мерцает при частом скрытии и появлении.
- Сравнение подсказки теперь идёт по исходной строке из string table, а не по переведённому тексту. Раньше `_stricmp` сравнивал идентификатор с уже переведённой строкой, поэтому каждый кадр заново вызывал `SetTextST`; заодно убран лишний перевод.
- Проверка: сборка не выполнялась. Войти в машину, навестись на дверь и на место, сохраниться в момент проявления подсказки и загрузить сохранение — подсказки двери и пересадки видимы и полностью непрозрачны после окончания проявления; открыть инвентарь во время проявления и закрыть — подсказка не остаётся полупрозрачной; обычное появление подсказок снаружи и в салоне не изменилось.

### Этап 198: звуки колёс и шин в `rs_car_info`

- `rs_car_info` теперь выводит и текущие звуки колёс в том же столбце, где перечислены звуки машины: для каждого колеса строки `<bone>.tire_drive` и `<bone>.tire_drive_damaged`, плюс общий `snd_tire_pop`. Громкость и частота читаются из микшера так же, как у остальных звуков, и печатаются только реально играющие лупы.
- Звуки шин клонируются в каждое колесо отдельно (`SWheel::tire_drive`, `SWheel::tire_drive_damaged`), поэтому выводятся именно эти экземпляры, а не шаблоны `m_tire_sound_*` из конфига машины. Имя кости отделяет колёса друг от друга; при отсутствии имени используется `wheel`.
- Проверка: сборка не выполнялась. Включить `rs_car_info 1` и `tire_sounds`, проехать по дороге и грунту: в списке звуков появляются строки `<bone>.tire_drive` с громкостью и частотой, при остановке они исчезают; после повреждения колеса появляется `<bone>.tire_drive_damaged`; после взрыва шины виден `snd_tire_pop`.

### Этап 199: зум камер — клавиша и колесо

- `CCar::ZoomCamera` теперь принимает `ECarZoomMode`: `Continuous` для клавиши и `FixedStep` для колеса. В `Continuous` третьеличные камеры по-прежнему вызывают `Move(cmd)` и получают `rot_speed.z * Device.fTimeDelta`, а пятая камера — переданный `step`. В `FixedStep` третьеличные камеры вызывают `Move(cmd, step)`, то есть меняют `dist` на фиксированную величину.
- Один щелчок колеса приближает или отдаляет камеру на `rot_speed.z * 0.05`. При `rot_speed.z = 10` это `0.5` за щелчок. Если скорость нулевая или отрицательная, используется фиксированный шаг `0.5`.
- Клавиатурный зум остаётся непрерывным: камеры 2–4 меняют `dist` на `rot_speed.z * dt` внутри `CCameraLook::Move`, а пятая камера перемещается на столько же вдоль взгляда.
- Проверка при `rot_speed.z = 10`: на второй камере один щелчок меняет дистанцию на `0.5` в пределах `lim_zoom` (`1..7`); на третьей и четвёртой — на `0.5` в пределах `1..10`. На пятой камере точка смещается на `0.5` вдоль взгляда вперёд или назад; на первой зум не работает. Шаг колеса не зависит от FPS.

### Этап 200: миграция здоровья колёс и дверей при изменении `max_health`

- Здоровье колёс и дверей хранилось в сейве абсолютным, а максимум брался из `[damage_items]` при `Init()`. Если максимум в конфиге менялся между сохранением и загрузкой, состояние ломалось: при уменьшении максимума `health > max` уводило `DamageLevel()` в переполнение, помечало деталь полностью повреждённой и блокировало дальнейший `Hit()` — колесо становилось «бессмертным»; при увеличении максимума абсолютное здоровье сохранялось, но доля повреждения уменьшалась; при переходе `max_health` с `0` (неубиваемая деталь) на `> 0` сохранённый `0` сразу трактовался как сломанное колесо. Двери страдали так же.
- `CSE_ALifeCar::SWheelState` и `CSE_ALifeCar::SDoorState` получили поле `MaxHealth` — максимум на момент сохранения. `-1` означает «неизвестен»: так помечаются старые сейвы без нового поля и сетевые пакеты.
- Поле сохраняется по обоим путям. В новом (advanced) пути `data_serialize` пишет его необязательным вложенным чанком `MaxHealth`, поэтому старые сейвы читаются без него, а старые сборки игнорируют лишний чанк. Рабочий старый (сжатый) путь `CSE_ALifeCar::data_save`/`data_load` пишет `MaxHealth` сразу после `health` каждой двери и колеса: `SPAWN_VERSION` поднят до `138` (`SPAWN_VERSION_CAR_PART_MAX_HEALTH`), запись выполняется при `g_SpawnWriteVersion >= 138`, чтение — при `m_wVersion >= 138`. Старые сейвы версии `137` и ниже читаются без поля и получают `-1`. Форматы `SDoorState::read/write`, `SWheelState::read/write` и сетевой `SyncWrite/SyncRead` не менялись.
- Тот же `data_load` принимает клиентский пакет сохранения (`M_SAVE_PACKET`), который пишет `CCar::SaveNetState`. Чтобы раскладка совпадала, `MaxHealth` добавлен туда же после состояния каждой двери и колеса. После загрузки объекта старым путём `CALifeObjectRegistry::get_object` повышает `m_wVersion` до `SPAWN_VERSION`, как это уже делает `CServerEntityWrapper::load`; иначе объект, загруженный из сейва `137`, читал бы клиентский пакет по старой раскладке.
- `CCar::shedule_Update` заполняет `MaxHealth` из `GetMaxHealth()` при выгрузке состояния дверей и колёс.
- `RestoreNetState` двери и колеса теперь вызывает `CDamagableHealthItem::RestoreHealth(savedHealth, savedMaxHealth, fromSave)`. Признак `fromSave` передаётся явно: при загрузке сейва (`CCar::RestoreNetState(CSE_PHSkeleton*)`) — `true`, при применении сетевого состояния — `false`:
  - `savedMaxHealth > 0` — сохраняется доля: `savedHealth / savedMaxHealth`, ограниченная `0..1`, умножается на текущий максимум. Уменьшение, увеличение и неизменность максимума обрабатываются одинаково.
  - `savedMaxHealth == 0` — деталь была неубиваемой; если сейчас у неё есть максимум, здоровье становится полным, а не нулевым.
  - `savedMaxHealth < 0` и `fromSave` — старый сейв без максимума: деталь восстанавливается с полным здоровьем. Старый файл не хранит ни максимум, ни долю повреждения, поэтому сохранить её невозможно; полное здоровье заодно не превращает бывшую неубиваемую деталь (`health = 0`) в сломанную после включения `max_health`.
  - `savedMaxHealth < 0` и `!fromSave` — сетевое состояние: максимум в сети не передаётся, здоровье остаётся абсолютным и ограничивается `0..max` (для неубиваемой детали — `0`).
- Явный признак нужен потому, что `-1` используется и старыми сейвами, и сетевыми пакетами. Если бы `-1` всегда означало «полное здоровье», удалённая машина в MP лечилась бы при каждом сетевом апдейте. Сетевой вызов передаёт `false`; `CCar::ApplyReportedState` по-прежнему копирует `-1` в серверную сущность, поэтому сохранённая машина с таким состоянием при следующей загрузке тоже получит полное здоровье — это осознанная плата за отсутствие максимума в сетевом формате.
- Сетевой формат `SWheelState::read/write` и `SDoorState::read/write` не менялся: в сети по-прежнему передаётся абсолютное здоровье, сервер и клиент предполагаются с одинаковым конфигом. Двери и колёса старых сейвов без `MaxHealth` загружаются с полным здоровьем; это осознанный выбор в пользу целых деталей вместо различения «сломанная деталь при старом максимуме» и «неубиваемая деталь при `max_health = 0`».
- Проверка: сборка не выполнялась. Selftest `car_part_max_health_save` пишет и читает текущий формат (`138`) через `Spawn_Write`/`Spawn_ReadWithOptions`, проверяет сохранение `MaxHealth`, включая `0`, совместимость с пакетом версии `137`, где максимум остаётся `-1`, и `RestoreHealth`: старый сейв с `fromSave` даёт полное здоровье, сетевое состояние сохраняет абсолютное, а сейв с максимумом восстанавливает долю. Вручную: сохраниться с колёсами и дверями, изменить `[damage_items]` в OGF-конфиге машины, загрузиться и проверить: уменьшение максимума не делает детали бессмертными и не сбрасывает их долю здоровья; увеличение сохраняет долю повреждения; переход `0 -> >0` даёт целое колесо; переход `>0 -> 0` делает деталь неубиваемой; старый сейв без `MaxHealth` загружается с полным здоровьем. Отдельно проверить ремонт, `rs_car_info` и синхронизацию в MP. Для проверки старого пути нужен сейв, сделанный уже этой сборкой (версия `138`): загрузить сейв версии `137` можно, но он даст полное здоровье деталей; для машин, которые после загрузки находятся в текущем уровне и имеют runtime-объект, повторное сохранение записывает `MaxHealth` из текущего конфига, а детали машин из других уровней так и остаются с неизвестным максимумом до повторного сохранения.

### Этап 201: rigid-двери без физического сустава

- Rigid-дверь — это кость двери, для которой в `bone_map` нет рабочего hinge-сустава (`joint == nullptr`). Такая дверь не открывается, не ломается и всегда стоит в bind-позе; её `state` навсегда остаётся `closed`. `Open()`, `Reopen()`, `Close()` и `Break()` для неё ничего не меняют и не запускают мотор, а `NeedsOpening` в пути выхода требует `joint != nullptr`, поэтому выход через rigid-дверь не ждёт 400 мс.
- `SDoor::Init()` теперь сначала читает секцию `[bone_name]` из user data модели, и только потом проверяет сустав. Поэтому `use_distance`, `non_enterable`, `non_exitable`, `open_torque_factor`, `hold_torque_factor`, `open_vel_factor`, `spring_loaded`, `hold_at_speed`, `broken_door_handle`, `lamba_door`, `exclusive_group` и `no_deactivate` применяются и к rigid-двери. Звуки `*_open`/`*_close` создаются только при наличии сустава: rigid-дверь их никогда не проигрывает. Куда смотрит «улица», определяется по визуальным границам створки, а не по оси сустава.
- Точка прицела и выхода rigid-двери берётся из кэша визуальных вершин створки (`ExitArea`, пространство bind-позы), затем из OBB кости. Если визуала и OBB нет, строится синтетическая тонкая коробка в начале кости, у которой ось толщины направлена наружу от машины. Для обычной двери с суставом остаётся прежняя точка по OBB, чтобы не сдвинуть выход у уже работающих моделей. `GetWorldPosition()` rigid-двери возвращает центр видимых границ створки, а не пивот сустава; `GetClosedWorldPosition()` для неё совпадает с текущей.
- Выход и подсказки: `GNearestDoor()` пропускает кость багажника (`GetTrunkBone()`) и сначала ищет ближайшую обычную дверь с суставом, а rigid-дверь использует только как fallback. `HasOpenNormalDoor()` и подсчёт `odcnt` пропускают rigid-двери, потому что они не соединяют салон с улицей. `RecalculateExitPosition()` и `DoExit()` используют `GetFallbackExitDoor()`: он предпочитает обычную дверь, затем rigid, и только при полном отсутствии подходящих берёт первую по порядку карты.
- Подсказка входа: `GetOutsideDoorAction()` теперь разрешает `Get_Door(bone, true)` и для rigid-двери возвращает новый `EDoorAction::Enter`, если дверь достижима и `CanEnter()` проходит по прицелу. `CActor` показывает для `Enter` ту же строку использования, что и для `Open` (`m_sUseAction` машины либо `m_sCarCharacterUseAction`). Сам вход по-прежнему идёт через `CCar::Enter()` и `CanEnter()`; новых обходных путей нет.
- Угол наведения rigid-двери сужен с 90° до 45° полуугла (`CarDoorRigidAimCos = cos(45°) = 0.70710678f`), то есть полный конус — 90°. Проверка идёт по нормализованному направлению взгляда и вектору на центр створки. Если нужен полный угол 45°, константу следует заменить на `cos(22.5°) = 0.92387953f`.
- Ограничение: rigid-дверь нельзя открыть или сломать, поэтому сквозь неё нельзя выйти «в любой момент» — проход разрешён только при наведении внутрь конуса и в пределах `use_distance`. Состояния `opened`/`broken` от старых сейвов для rigid-двери игнорируются и восстанавливаются как `closed`.
- Rigid-багажник остаётся `closed`, но его инвентарь всё равно доступен. Это отдельная механика, а не перевод состояния: `CCar::Use()` при нажатии на багажник без сустава открывает ящик напрямую (`StartCarBody`), минуя открытие/закрытие крышки. Наведение, дистанция `use_distance` из секции `[bone_name]` и проверка попадания в кость багажника по-прежнему выполняются в `TryTrunk()`, поэтому инвентарь открывается только по прицелу и только в пределах своей дистанции, а состояние багажника не меняется ни при открытии, ни при закрытии ящика. У рекурсивного багажника (цепь `doors_use_recursive`) инвентарь разрешён только после того, как цепь открыта: rigid-створки в цепи считаются уже открытыми при проверке `AreRecursiveDoorsOpened()` и пропускаются в `UpdateRecursiveDoors()`, поэтому жёсткая створка не заклинивает цепь и не мешает закрыть её обратно.
- Проверка: сборка не выполнялась. На машине, у которой дверь без физического сустава (например, модель из карпака с жёсткой створкой), проверить: снаружи при наведении на створку появляется подсказка входа, при наведении мимо (больше 45° от центра створки) — нет; вход и выход работают, дверь не дёргается и не проигрывает звук открытия; из салона эта дверь не показывает «Открыть дверь» и не считается открытой; рядом с обычной дверью с суставом выход выбирает её, а не rigid; багажник не перехватывает выход; сохранение и загрузка оставляют rigid-дверь закрытой; на обычных машинах с суставами поведение дверей, выхода и подсказок не меняется. Для rigid-багажника отдельно: инвентарь открывается с первого нажатия и в пределах `use_distance`, закрытие ящика не меняет состояние, повторное нажатие снова открывает инвентарь; если багажник входит в рекурсивную цепь (`doors_use_recursive`), он доступен только после открытия цепи, а после выхода из ящика цепь корректно закрывается.

### Этап 202: sprint + use не выбрасывает водителя из машины

- Причина: `CCar::GetNearestDoor()` в самом начале смотрел на зажатый `Shift` и возвращал `NULL` — это ярлык «толкнуть/потащить машину», который используется снаружи. Из салона `kUSE` приходит через `CActor::ActorUse()` → `GEG_PLAYER_DETACH_HOLDER` → `use_Holder(nullptr)` → `CCar::Use()`. Когда дверь не находилась, `Use()` уходил в `Exit()`, возвращал `true`, и `detach_Vehicle()` выбрасывал актёра из машины. Поэтому `Shift + F` на двери из салона выходил из машины вместо закрытия двери, а обычный `F` закрывал её.
- Теперь ярлык «толкнуть/потащить» работает только снаружи: проверка `Shift` выполняется, лишь когда локальный актёр не сидит в этой машине (`g_actor->GetCar() != this`). Водительское и пассажирское место одинаково считаются «внутри», поэтому зажатый `Shift` их не затрагивает. Внутри машины `GetNearestDoor()` ищет дверь как обычно, `Use()` переключает прицельную дверь, и дополнительное нажатие `Shift` на результат не влияет.
- Проверка: сборка не выполнялась. Сидя в машине в первом лице навести на дверь и нажать `F` — дверь открывается/закрывается как раньше; повторить с зажатым `Shift + F` — результат тот же, актёр остаётся на месте, камера и подсказка не меняются; проверить открытую и закрытую дверь, а также дверь в `exclusive_group`. Снаружи `Shift + F` по машине по-прежнему толкает её и не сажает игрока; `Shift + F` по трупу или предмету сохраняет прежний захват.

### Этап 203: скорость трупа от удара машиной

- Причина: `CreateShell()` берёт стартовую скорость рэгдолла из `CPhysicsShellHolder::GetCharacterVelocity()`. У стоящего NPC она около нуля, поэтому убитый машиной труп падал под колёса и оставался в геометрии машины.
- Добавлен ключ `ram_corpse_speed_factor` (множитель, по умолчанию `1`, диапазон `0..10`) в секцию машины в `vehicles.ltx`. Читается в `CCar::LoadHandlingAndCameraDefinitions()` рядом с остальными `ram_*`; `0` отключает эффект.
- Новый `CCar::CorpseHitVelocity()` считает скорость трупа: горизонтальная нормаль удара (`SHit::direction()`) ориентируется по движению машины; вертикальная или вырожденная нормаль заменяется самим направлением движения. Величина — проекция горизонтальной скорости машины на это направление, поэтому боковое скольжение не запускает труп вперёд на полной скорости. Результат умножается на `ram_corpse_speed_factor` и ограничивается `ram_max_push_speed`; при нулевой проекции или ниже `ram_min_speed` скорости не присваивается.
- `CCharacterPhysicsSupport::KillHit()` определяет машину из `SHit` (машина или её водитель, только `eHitTypeStrike`). Свободному рэгдоллу задаётся готовая скорость без общих post-death множителей: при `ram_corpse_speed_factor = 1` он получает проекцию скорости машины (при лобовом ударе — всю горизонтальную скорость) с учётом `ram_max_push_speed`.
- В первой версии смерть через анимацию не получала скорость; отложенная передача скорости реализована на этапе 212.
- Коррекция позиции (`CollisionCorrectObjPos` / `FlyTo`) не менялась: скорость присваивается в обоих режимах команды.
- Значение `rs_car_death_correction` по умолчанию изменено на `0`; прежняя активационная постановка включается через `1`.
- Проверка: сборка не выполнялась. Вручную сбить стоящего NPC и мутанта на 20–40 км/ч: труп отлетает вперёд, не остаётся под машиной; проверить `ram_corpse_speed_factor` = `0`, `0.5`, `1`, `3`, `10`; боковой удар, задний ход, наезд на уже лежащий труп (эффекта нет), смерть с death-анимацией. Убедиться, что машина после удара не дёргается и живой push не изменился.

### Этап 204: ускоренный боковой ход рычага КПП

- В `CCarDashboard::UpdateGear()` ход рычага вбок между канавками `gear_left_angle` / `gear_middle_angle` / `gear_right_angle` теперь выполняется со скоростью вдвое выше хода по X между `gear_park_angle_x` / `gear_drive_angle_x` / `gear_reverse_angle_x`; раньше он был вдвое медленнее. Множитель хода по X не менялся, общий `gear_speed` действует на оба направления.
- Проверка: сборка не выполнялась. На машине с `gear_manual = true` переключить передачи с разными канавками (`1↔2`, `3↔4`, `1↔R`) — рычаг уходит вбок заметно быстрее, чем вдвигается в передачу по X; автоматический рычаг (`gear_manual = false`) по-прежнему ходит только по X.

### Этап 205: разделение порогов collision damage

- `ram_damage_min_speed` удалён: гейт по скорости машины в км/ч больше не обнуляет `fContactSpeed`. Порог урона теперь задаётся только контактной скоростью жертвы.
- `ram_crash_speed_min` разделён на `ram_crash_speed_min_lower` (только понижает родной `ph_crash_speed_min`) и `ram_crash_speed_min_override` (абсолютное значение в обе стороны). `ram_crash_speed_max` аналогично: `ram_crash_speed_max_lower` и `ram_crash_speed_max_override`.
- Если для одного порога заданы оба ключа, побеждает `*_override`; в лог пишется предупреждение.
- Если после резолвинга `effective_max <= effective_min`, `effective_max` поднимается до `min + 1`; при включённом `rs_car_damage_debug` в лог пишется предупреждение, что урон достигает максимума в пределах 1 м/с.
- `GetRamDamageMinSpeed()` удалён из `CPhysicsShellHolder`/`CCar`; добавлены `GetRamCrashSpeedMinLower/Override` и `GetRamCrashSpeedMaxLower/Override`.
- Debug-лог `rs_car_damage_debug` больше не печатает `ram_min`; эффективные и родные пороги сохранены.
- В `vehicles.ltx` новые ключи внесены с комментариями; старые `ram_crash_speed_min`/`ram_crash_speed_max` и `ram_damage_min_speed` больше не читаются.
- Проверка: сборка не выполнялась. Обычный мутант, «толстый» мутант, актёр и mp_actor: `_lower`, `_override`, оба ключа сразу, `-1`; `min_override > native_max` и `max_override < min` — предупреждение и `max = min + 1`; медленный накат и быстрый бег актёра в стоящую машину; толкание и трупы не изменились.

### Этап 206: звуки шин на мокрой дороге

- При `tire_sounds = true` секция машины в `vehicles.ltx` может задать `tire_sound_road_wet` для качения и `tire_skid_sound_road_wet` для скольжения. Они заменяют дорожные звуки только там, где обычно играют `tire_sound_road` и `tire_skid_sound_road`. У грунта, травы и воды остаются свои звуки; погружённое колесо использует звук воды.
- Сцепление снижается при любой положительной потере от дождя с учётом укрытия. При исходной потере ровно `0.02` дорога считается сухой, выше — мокрой. Этот порог используется и для дыма шин (этап 229). Если мокрый ключ отсутствует, пуст или его `.ogg` не найден, используется соответствующий обычный дорожный звук этой машины. Качение и скольжение переключаются независимо.
- Проверка в игре: проехать и затормозить на одной дороге при слабом и сильном дожде, затем под крышей и в воде. Убрать только мокрый звук скольжения: на мокрой дороге качение должно остаться мокрым, а занос — звучать как на сухой.

### Этап 207: плавное начало звука скольжения шин

- Для каждого колеса громкость `tire_skid_sound_*` умножается на `clamp(2 × t, 0, 1)`, где `t` — секунды с первого контакта, на котором сработало условие скольжения. Через 0,25 с слышно 50 % расчётной громкости, с 0,5 с — 100 %. Повторы звука во время одного заноса продолжают тот же отсчёт; новое скольжение после восстановления сцепления или отрыва колеса начинается с нуля.

### Этап 208: настройка потери сцепления от дождя

- `rain_friction_loss_scale` в секции машины `vehicles.ltx` умножает потерю сцепления после учёта интенсивности дождя и укрытия. В `[m_car_base]` и при отсутствии ключа значение `1.0` сохраняет прежнее поведение. При максимальном дожде на открытом месте это потеря около 12,38 %; `0` отключает её, `0.5` даёт 6,19 %, `2` — 24,76 %. Потеря ограничена 100 %.
- Выбор мокрых дорожных звуков по-прежнему зависит от исходной потери (`> 0.02`), поэтому они слышны и при `rain_friction_loss_scale = 0`. На колесо в воде дождевой множитель не действует.

### Этап 209: тахометр и манометр следуют за звуком двигателя при нитро

- При активном нитро целевые показания 3D-тахометра и манометра `pressure` увеличиваются на 5 % — на тот же коэффициент, что и частота звука двигателя. При включении и выключении нитро обе стрелки движутся со штатным сглаживанием. Эффект работает и без звука; фактические обороты двигателя и переключение передач не меняются.
- Для `pressure` прибавка отсчитывается от нуля шкалы (`pressure_offset`), верхний предел по-прежнему задаёт `pressure_max_angle`. На тормозные манометры `brakes_pressure` и `brakes_pressure_apply` нитро не влияет.

### Этап 210: общая точка камеры в осях посадки

- `camera_pos_firsteye_seat_offset` в модельном `[car_definition]` задаёт одно смещение для всех мест в салоне. Камера использует ту же матрицу посадки, что и игрок, включая поправки положения и поворота. С ключом отдельные пассажирские координаты не требуются; без него сохраняются прежние позиции и предупреждения.
- Исходный замер по водительскому месту «Нивы» (`veh_niva_u_02.ltx`) даёт `0, 0.701, 0` в осях `seat_left` с учётом `driver_position`. Общее смещение для карпака настраивается в `[veh_base_car_definition]`.
- Проверка в игре: пересесть между тремя местами `veh_kamaz_u_05` (наклон `−12°`), затем перейти из салона на турель `veh_uaz_u_07_gun` и обратно. Убрать общий ключ и сверить старые водительскую и пассажирские позиции; при включённом ключе внешние виды и камера турели должны совпадать с прежними.

### Этап 211: растяжение рук водителя при дальнем хвате

- `driver_hands_stretch` (`0..1`, по умолчанию `0`) делит нехватку длины между сдвигом плеча и удлинением руки. При `0` сохраняется прежний сдвиг; при `1` плечевой сустав остаётся на месте после настройки `driver_hands_shoulder_width`. Например, при нехватке 8 см и значении `0.5` плечо смещается на 4 см, а рука удлиняется суммарно на 4 см.
- Прибавка распределяется пропорционально длинам участков плечо–локоть и локоть–запястье. Рукав удлиняется вдоль руки, кисть и пальцы сохраняют размер. Каждая рука рассчитывается отдельно для своей текущей цели на руле, в перехвате или на рычаге КПП.

### Этап 212: старт рэгдолла вне точки удара машины

- `ram_corpse_teleport_factor` в секции машины задаёт стартовое смещение NPC и мутантов: при `1` — 0,1 м на 10 км/ч, 1 м на 100 км/ч; `0` отключает только смещение. Направление — от центра кузова к центру тела по горизонтали, при совпадении центров — по движению машины. Путь сокращается перед препятствием и на границе уровня.
- Рэгдолл или анимация смерти стартует из новой точки до первого шага физики. В обоих режимах коррекции эта точка служит начальной; `ram_corpse_speed_factor` передаёт скорость уже свободному телу. Повторное касание трупа не переносит его ещё раз.
- Для проверки в игре: сначала изолировать смещение (`teleport = 1`, `speed = 0`), затем отлёт (`0`, `1`) и оба эффекта (`1`, `1`). Сценарии для NPC, мутанта, борта, заднего хода, стены и анимации смерти — в [проверке столкновений](transport-cars-collision.md#5-проверка). Игровой прогон этого этапа ещё не выполнен.

### Этап 213: скорость кузова по вектору телепорта

- Направление отлёта теперь совпадает с направлением смещения из этапа 212, в том числе у борта и при заднем ходе. Проекция на нормаль и ограничения толкания живых из этапа 203 больше не применяются к трупу.
- При `ram_corpse_speed_factor = 1` свободное тело получает полный модуль скорости кузова в момент контакта, даже у стены, с выключенным телепортом или после анимации смерти. При `0` сохраняется штатная скорость. Для сверки скорости при ударе и при назначении служит `rs_car_damage_debug 1` — см. [сценарии проверки](transport-cars-collision.md#5-проверка).
- В изолированной проверке кода ODE и Box3D сверены скорость подвижных костей сразу после назначения, направление у борта, наискосок и задним ходом, выбор из двух машин и однократный запуск при выходе из анимации. Блокировка смещения до нуля и торможение после удара не изменили скорость отлёта. Игровой прогон этого этапа не выполнялся.

### Этап 214: свободный ход вниз и вес колеса

- `suspension_free_droop` задаёт свободный ход вниз по оси подвески ODE. Возвратное усилие начинается от конца этого хода; при сжатии пружина работает от исходной точки. `wheel_gravity` позволяет отдельно сравнить подвеску с весом колеса и без него, в том числе при нулевом свободном ходе. Оба ключа можно переопределить для отдельного колеса.
- В `rs_car_info 1` видны фактический режим гравитации и ход в метрах. [Пример LTX и условия сравнения](transport-cars-ext-spec.md#свободный-ход-подвески-и-гравитация-колеса).
- Изолированно проверены настройки, сжатие, переход через порог 0,20 м, зеркальные колёса, наклонённый и перевёрнутый кузов, демпфер и допустимое смещение при загрузке. На стенде с неподвижным кузовом проверено равновесие с весом колеса и без него при разных шагах физики. Игрового прогона не было.

### Этап 215: сохранение хвата при повороте головы водителя

- С `driver_first_person_escape_keep_grip = true` взгляд в сторону меняет позу плеч и локтей. Положение и разворот кистей на ободе и рычаге, а также траектории перехвата и переключения передачи остаются привязанными к салону. Для дальнего хвата по-прежнему действует `driver_hands_stretch` (этап 211).
- На изолированном скелете прошли 108 сценариев: сравнивались положение и ориентация обеих кистей в движущемся наклонённом салоне, включая смену позы при повёрнутой голове, оба направления взгляда, перехват, переход к рычагу левой и правой рукой и возврат. Без нового ключа и при `false` результат совпал с прежним в пределах погрешности. Игрового прогона не было.
- Проверка в игре: повернуть голову за порог в обе стороны и вернуть по центру; повторить во время перехвата, на пути к рычагу, при удержании и на обратном пути. Сменить экипировку при повёрнутой голове и сверить хват после возврата. Сравнить плечи при `driver_hands_stretch = 0` и `1`; без нового ключа руки должны поворачиваться целиком, с `driver_first_person_escape_angle = 0` оба режима должны совпадать.

### Этап 216: сохранение посадки ног водителя и пассажиров при повороте головы

- `driver_first_person_escape_keep_legs = true` оставляет таз, бёдра и ступни в позе текущего сиденья у водителя и на всех пассажирских местах. Только торс доворачивается на превышение порога вокруг оси этого сиденья. Без ключа или при `false` поворачивается вся модель. Настройки хвата и растяжения отдельных рук водителя по-прежнему независимы.
- На изолированном стенде прошли 408 сценариев на 13 скелетах игрока из «Зова Припяти» и 4 из «Тени Чернобыля». При неизменном направлении взгляда проверена пересадка водитель → пассажир → другой пассажир → водитель с разным наклоном и смещением сидений. Проверки охватили все шесть пассажирских мест, включённый, выключенный и отсутствующий ключ, смену костюма, анимированную и замороженную позы, скрытую голову и видимые руки пассажира. Игрового прогона не было.
- Проверка в игре: пересесть при повёрнутой камере с водительского места на два пассажирских с разным наклоном и обратно. На каждом посмотреть за порог влево и вправо, затем по центру: с включённым ключом ступни сохраняют посадку, с выключенным поворачиваются вместе с телом. Сверить руки пассажира и хват водителя на руле и рычаге. Повторить со сменой костюма и с `driver_first_person_animations = false`; проверить вид снаружи, переход на турель и выход из машины.

### Этап 217: автопереключение передач только с водителем

- Если игрок вышел или пересел на пассажирское место, коробка сохраняет выбранную передачу. Это касается как переключений на ходу, так и понижения почти на месте с затянутым ручником. Уже начатое переключение завершается; следующее автоматическое переключение возможно после возвращения за руль.
- При пересадке во время торможения сброс педалей не включает задний ход. Удерживаемый триггер геймпада на пассажирском месте тоже не меняет направление движения.
- На изолированном стенде прошли 39 сценариев: пустая машина, водитель и все шесть пассажирских мест, высокие и низкие обороты, ручник, пересадка с нажатой педалью, завершение начатого переключения и возврат к автоматическому режиму за рулём. Игрового прогона не было.

### Этап 218: возврат к автоматическому переключению после выхода с зажатой кнопкой

- При новой посадке машина сбрасывает удержание кнопки повышения или понижения передачи. Если отпустить кнопку пешком и снова сесть за руль, коробка переключается без повторного нажатия. При `rs_car_auto_transmission 0` она остаётся в ручном режиме.
- На изолированном стенде прошли 32 сценария повторной посадки: клавиатура и геймпад, повышение и понижение, обычный выход и принудительное отсоединение, отпускание пешком или после возвращения, автоматический и ручной режимы. Без сброса при посадке залипание воспроизвелось после принудительного отсоединения на обоих устройствах. Повторно прошли 39 проверок коробки из этапа 217 и синтаксическая проверка `Car.cpp`. Сборки и игрового прогона не было.

### Этап 219: выход у выбранной двери КамАЗа

- У `veh_kamaz_u_05_old.ogf` и `veh_kamaz_u_05.ogf` совпадают общий bounding box, вершины и физические формы. Изменились визуальные боксы костей. Из-за наклона бокса левой двери прежний расчёт на новой модели ставил ноги в `(-0,092; 1,303; 3,585)` — внутри коллизии кабины.
- Точка выхода теперь отсчитывается от порога закрытой двери в текущей позе кабины. Наружная сторона определяется от занятого сиденья. Кузов проверяется в конечной точке, а открытая створка, статика и соседние физические объекты — на всём пути от порога. Если у середины тесно, ищется место рядом на той же стороне.
- На численном стенде прошли 200 сценариев на двух OGF: обе двери, все три сиденья, разные углы открытия, поворот машины и кабины, тонкая преграда и соседний КамАЗ. Также проверены жёсткая и деактивированная дверь, отсутствие пригодных границ, люк и переворот. При 78–80° обе модели дают прежние свободные точки слева и справа: `(±1,585; 1,444; 3,177)` в координатах машины. `CarDoors.cpp` прошёл синтаксическую проверку MSVC; сборки и игрового прогона не было.
- Проверка в игре: на новой модели поочерёдно выйти через левую и правую дверь, затем повторить с пассажирского места. При свободном проходе игрок должен оказаться возле порога. Если открытый проём перекрыт стеной и выход сработал, игрок должен оказаться над дверью, а не за стеной.

### Этап 220: выход за свободный край приоткрытой двери

- Если середину проёма занимает створка, движок ищет место вдоль порога от петли, пока игрок не поместится рядом со свободным краем. У обеих моделей КамАЗа при 10° ноги оказываются примерно на 40 см за краем порога, при 30° — на 30 см. При 78–80° точка остаётся у середины, как на этапе 219.
- Для смещённой точки проверяется также проход от края самого проёма. Столб у середины не мешает выйти у свободного края. Если стена или соседняя машина перекрывает проход, игрок выходит над дверью.
- На численном стенде прошли 392 сценария на двух OGF, включая обе двери, три сиденья, переднюю и заднюю петлю, косую установку двери на подвижной кабине, стену длиной ровно в проём и препятствие за свободным краем. `CarDoors.cpp` прошёл синтаксическую проверку MSVC. Сборки и игрового прогона не было.
- Проверка в игре: выйти сразу после начала открытия двери на свободном месте, затем повторить вплотную к стене. В первом случае игрок должен оказаться у свободного края, во втором — над дверью, если стена перекрывает проход.

### Этап 221: единый порог доворота в салоне и ключи видимости `driver_hide_*`

- За порогом `driver_first_person_escape_angle` посадка ног водителя и пассажиров и хват отдельных рук водителя сохраняются автоматически. Переключатели `driver_first_person_escape_keep_grip` и `driver_first_person_escape_keep_legs` из этапов 215–216 больше не читаются. При нуле или без угла доворота нет.
- В секциях машин `hide_driver_first_person` переименован в `driver_hide_first_person`, а `hide_driver_head_arms_first_person` — в `driver_hide_head_arms_first_person`. Значения по умолчанию остаются `true` и `false` соответственно. [Пример и поведение](transport-cars-ext-spec.md#поворот-головы-в-салоне).
- Сверены все 75 секций `vehicles.ltx`, включая унаследованный порог 90° и переопределения видимости у старых ЗАЗ и трактора. Четыре изменённых `.cpp` прошли синтаксическую проверку MSVC. Сборки и игрового прогона не было.

### Этап 222: нейтральное положение `gear` на пассажирских местах

- При прямой посадке пассажиром и при пересадке с водительского места рычаг показывает ту же нейтраль, что и в пустой машине. Штатное движение рычага возобновляется за рулём; выбранная передача КПП сохраняется.
- В изолированной проверке ручного и автоматического рычагов сверены показания на первой и задней передачах для всех шести пассажирских мест: прямая посадка, пересадка за руль и обратно, выход. `Car.cpp` прошёл синтаксическую проверку MSVC. Игрового прогона не было.

### Этап 223: положение `P` автоматического рычага только без водителя

- Выключение двигателя больше не переводит рычаг `gear` в `P`. Пока игрок за рулём, рычаг показывает `D` или `R` по выбранной передаче. При выходе и пересадке на пассажирское место он переходит в `P` даже на ходу.
- Изолированно проверены выключение двигателя на месте, остановка накатом через прежний порог 1 км/ч и возвращение за руль с заглушённым двигателем. `CarDashboard.cpp` прошёл синтаксическую проверку MSVC. Игрового прогона не было.

### Этап 224: ограничение скорости притягивания машины «мясорубкой»

- Причина: `CTeleWhirlwindObject::raise()` считает `accel = strength / mag³` и включает ветку коррекции «долететь до центра за один `fixed_step`». При `throw_in_impulse = 4000` у центра скорость достигала сотен м/с, поэтому машина мгновенно оказывалась в центре.
- В секцию машины `vehicles.ltx` добавлен ключ `mincer_pull_speed_limit` (`[m_car_base]`, м/с, по умолчанию `0` — без ограничения, диапазон `0..100`, в аддоне стоит `8`).
- `CCar::LoadHandlingAndCameraDefinitions()` читает ключ. `CTeleWhirlwindObject` кэширует значение при создании объекта и ограничивает им компонент силы вдоль направления на центр, поэтому кап покрывает обе ветки `raise()`. Собственная скорость машины не тормозится: если она уже движется к центру быстрее лимита, тяга просто не добавляется. Кап трёхмерный, включая вертикальный подъём.
- NPC, трупы и предметы тянутся как раньше; обычные гравитационные аномалии используют другой путь и не затронуты.
- Проверка: `cmake --build build --config RelWithDebInfo --target xrEngine` прошла без ошибок; автономный расчёт по той же формуле даёт предел `8 м/с` вместо ~`100 м/с` у центра. Игрового прогона не было.

### Этап 225: при входе в третьем лице закрываются все входные двери

- Причина: `CCar::Use()` закрывал только `GNearestDoor()`. Если у машины было открыто несколько створок, после посадки вокруг кабины оставались распахнутые двери.
- `GNearestDoor()` не подходит как критерий: он отбрасывает `non_exitable` и берёт ближайшую к актёру дверь, тогда как вход разрешён и через `non_exitable`, если дверь не `non_enterable`.
- Добавлен `CCar::CloseEnterableDoors()` (`CarDoors.cpp`): перебирает `m_doors` и вызывает `Close()` для дверей с петлёй, кроме багажника и `non_enterable`; `closed`/`closing`/`broken` пропускаются, потому что у `Close()` нет ветки `broken`, а rigid-дверь всегда закрыта.
- `CCar::Use()` в третьем лице вызывает новый хелпер вместо закрытия одной ближайшей двери. Первое лицо не изменилось.
- Проверка: сборка не запускалась, игрового прогона не было. Сценарии для ручной проверки: одна открытая дверь, несколько открытых, `broken`, багажник, `non_enterable`, rigid-дверь, вход в первом лице.

### Этап 226: звук срабатывания подвески

- В `[car_sound]` добавлен необязательный ключ `suspension_sound`: один путь или список вариантов через запятую. Загрузка списка вынесена в общий `LoadCarSoundList()`, которым теперь пользуется и `transmission_switch`; элементы без папки наследуют папку первого.
- Звук запускается, когда колесо впервые сжимается дальше `suspension_distance` в ветке `suspension_force_inc > 0`, то есть в момент включения дополнительного усиления. Колесо может снова запустить звук только после возврата в зону; постоянное сжатие не даёт повторный звук на каждом физическом шаге. Если ключ не задан, запрос не создаётся.
- Позиция события запоминается в физическом шаге как позиция колеса в осях машины, поперечная координата (`x`) обнуляется. Сам звук стартует отложенно через существующую очередь `SoundEventSuspension` (`PhDataUpdate` не имеет права запускать звук) и продолжает следовать за машиной, пока играет.
- Общий таймаут машины 0.3 с: после старта звука ни это, ни другое колесо не запускает следующий в течение окна, поэтому одновременное сжатие левого и правого даёт один удар.
- Вариант выбирается случайно среди свободных сэмплов; частота — случайная `0.93..1.07`. Громкость зависит от последующего хода колеса (этап 228).
- `rs_car_info` показывает играющие `snd_suspension[N]`.
- Проверка: сборка не запускалась. Нужен ручной прогон: с `suspension_sound` в машине с `suspension_force_inc > 0` проехать по неровностям — звук должен появляться в момент сжатия, слышаться по центру машины и не строчиться чаще ~3 раз в секунду; без ключа — тишина; список из двух-трёх файлов должен чередоваться без `Can't find sound` в логе.

### Этап 227: звук переключения света

- В `[car_sound]` добавлен необязательный ключ `lights_sound`: один путь или список вариантов через запятую. Используется тот же `LoadCarSoundList()`, что и для `transmission_switch`/`suspension_sound`, поэтому элементы без папки наследуют папку первого. Если ключ не задан, переключение света беззвучно.
- Переключение света из ввода (клавиатура и геймпад) теперь идёт через `CCar::ToggleLights()`: он переключает группу фар и запускает один случайный вариант `lights_sound`. Тот же путь используется для смены состояния чужой машины в сетевом синхроне, поэтому соседняя машина тоже щёлкает. Восстановление света из сейва и `TurnOffAllLights()` оставлены на прямом вызове и не звучат.
- Один и тот же список играет и при включении, и при выключении; отдельного ключа для направления нет. Каждое нажатие воспроизводит сэмпл с начала, поэтому быстрое «вкл-выкл-вкл» не проглатывает клики. Громкость — `snd_volume`, частота — случайная `0.95..1.05`, позиция — `relative_pos` машины.
- Звук считается салонным: флаги `sm_NoCarFactor | sm_NoOCC` и игнор bus shaders, как у `transmission_switch`. `interior_volume` и салонный low-pass к нему не применяются, потому что рычаг нажимают внутри машины. Уличный `suspension_sound` оставлен без этих флагов и глушится в салоне.
- `rs_car_info` показывает играющие `snd_lights[N]`.
- Не затронуты: скриптовое переключение отдельного света через object action (там звук не запускается) и аварийное выключение света.
- Проверка: сборка не запускалась. Ручной прогон: с `lights_sound` включить и выключить свет с клавиатуры и геймпада — по одному клику на каждое действие, звук у машины, не в точке камеры; без ключа — тишина; список из двух-трёх файлов чередуется без `Can't find sound`; загрузка сейва со включённым светом не щёлкает.

### Этап 228: громкость удара подвески по глубине сжатия

- `suspension_sound` стартует при пересечении порога с половиной `snd_volume`. Громкость того же сэмпла растёт без перезапуска до полного `snd_volume` при двойном пороге; при полутора порогах множитель равен `0.75`. Для нулевого или близкого к нулю порога остаётся `0.5`.
- Учитывается максимальное сжатие, даже если колесо успело отскочить между кадрами. Колёса, принимающие один удар, усиливают один звук; одновременные запросы дают позицию колеса с наибольшим множителем. Отбой и последующие удары не меняют громкость уже затухающего удара.
- Проверка: прошли 26 сценариев на стенде с подменой микшера, включая короткое сжатие между кадрами, несколько колёс и перекрывающиеся сэмплы. При неизменной громкости повторных команд микшеру не было; из физического шага звуковой API не вызывался. `Car.cpp`, `CarSound.cpp` и `CarEngine.cpp` прошли синтаксическую проверку. Сборка движка и игровой прогон не запускались.

### Этап 229: накопительный прогрев шин и дым на мокрой дороге

- На любом покрытии каждый физический шаг с пробуксовкой, тормозным скольжением или боковым заносом прогревает шину, если на этом контакте обычно появились бы частицы. Несколько контактов одного колеса за шаг засчитываются один раз. Без такого контакта шина остывает, в том числе в воздухе.
- На мокрой дороге дым разрешён с 2 с накопленного прогрева; предел — 4 с. После полного прогрева пауза в 2 с оставляет шину ровно на пороге, в 4 с — полностью остужает. Остаток прогрева переносится между покрытиями.
- На стенде прошёл 71 сценарий: границы 2/4 с при разных частотах физики, паузы, несколько контактов одного колеса, независимость колёс, смена покрытия, вода и отсутствие мокрого звука. Три изменённых `.cpp` прошли синтаксическую проверку. Сборка и игровой прогон не запускались.
- Для проверки в игре: начать занос на холодной мокрой дороге, прервать и возобновить его; повторить с прогретыми на сухом асфальте шинами. Проверить, что до появления дыма слышен занос, видны следы, а при въезде в воду сразу появляются брызги.

### Этап 230: личное оружие в машине

- В секцию машины `vehicles.ltx` добавлены два независимых ключа. `personal_weapon_policy = none | passenger | passenger_and_driver` (по умолчанию `none`) решает, кому разрешено личное оружие: `passenger` оставляет только пассажирские места, `passenger_and_driver` — водителя и пассажиров. Любая активная турель запрещает оружие независимо от политики. `personal_weapon_class = pistol | firearm` (по умолчанию `pistol`): `pistol` разрешает `INV_SLOT_2`/`PISTOL_SLOT_NEW`, `firearm` дополнительно `INV_SLOT_3`. Нож, бинокль, RPG7, RG6 и огнемёт исключены в любом режиме; подствольник в составе винтовки допустим. Неизвестное значение пишется в лог и сбрасывается к дефолту. Ключи не связаны с `allow_inventory_control`, который по-прежнему отвечает только за багажник и инвентарь машины.
- В `[animations]` модельного ltx добавлен `driver_gun_animation_type = 0..3` — полнотельный набор `steering_idle_<type>_*` для водителя с оружием. Без ключа или при значении вне диапазона используется `driver_animation_type` (второй случай — с предупреждением в лог).
- Блокировка слотов централизована в `CCar`: при входе отправляется `INV_STATE_BLOCK_ALL`, затем разблокируются слоты, где лежит подходящее оружие. Блокировки инвентаря счётчиковые, поэтому машина хранит фактически отправленную маску и снимает только её — на выходе, при смене места и при изменении политики. Перед разблокировкой сбрасывается предыдущий активный слот, иначе `SetSlotsBlocked()` достал бы оружие сам. Повторные `SetWeaponHideState(INV_STATE_BLOCK_ALL)` из `attach_Actor`/`detach_Actor` удалены.
- `holder_custom::allowsInventoryActions()` отделяет инвентарные действия от `allowWeapon()`: в машине клавиши инвентаря доходят до актёра только при разрешённом личном оружии. На турели и при `none` поведение прежнее. Клавиши оружия подавляют зум и оптику (`kWPN_ZOOM*`), колесо мыши остаётся зумом камеры.
- `kWPN_1..7` в `CarInput.cpp` сначала спрашивают `HandlePersonalWeaponHotkey()`: подходящий слот достаёт оружие обычным действием инвентаря; повторное нажатие по уже активному оружию вызывает `SelectPersonalWeaponTurret()` (последняя использованная турель, иначе первая с текущим орудием; турель без `GetCurrGun()` пропускается). Если турелей нет, клавиша уходит в инвентарь и оружие убирается. Если в слоте нет личного оружия, остаётся прежний выбор турели по номеру. `SelectTurret()` запоминает последнюю турель и сразу пересчитывает политику.
- В первом лице HUD-оружие рисуется через `HasPersonalWeaponHud()`; `psHUD_FOV` обновляется и в машине, поэтому зум пешком не переносится. У актёра скрываются голова и руки (в том числе у пассажира), IK-руки водителя `CCarDriverHands` отключаются. Выстрел идёт вдоль камеры машины.
- В третьем лице водитель с оружием использует полнотельную позу `steering_idle_<type>_*`, поверх которой `UpdateVehicleWeaponTorso()` играет торс-слой оружия (покой, доставание, убирание, перезарядка, выстрел). `driver_animation_set` для вооружённого водителя игнорируется; `steer_Vehicle()` не запускает циклы руля. Пассажир сохраняет сидячие ноги и голову, торс получает обычную анимацию оружия. Поза пересобирается только на переходе «оружие достано/убрано», а не каждый кадр. Мир-оружие в третьем лице рисуется только для активного личного оружия.
- Ограничения: зум и оптика не поддерживаются; отдельной MP-синхронизации нет (событие смены слота не отправляется), фича рассчитана на одиночную игру.
- Проверка сборки: `RelWithDebInfo` и `Debug` для цели `xrGame` собираются и линкуются. Первая сборка выявила обращение к несуществующему `CCarTurret::HasValid()`; выбор турели теперь проверяет `GetCurrGun()`. Игровой прогон заблокирован проблемой контента, не связанной с транспортом: при загрузке уровня (и новой игры, и тестового сейва с машиной) `CAI_Space::load` пишет `graph/cross-table/AI-map identity mismatch for 'zaton'`, после чего уровень падает в `GameGraph::CHeader::level ... there is no specified level in the game graph : 0`. До кода машины управление не доходит, поэтому ручной чек-лист ниже ещё не выполнен. Ручной чек-лист:
  - `none`: клавиши `1..7` только переключают турели, оружие недоступно; `passenger` — водитель не может достать, пассажир может; `passenger_and_driver` — оба.
  - `pistol`: винтовка не достаётся, пистолет достаётся; `firearm`: винтовка достаётся, а нож, бинокль, RPG7, RG6 и огнемёт — нет.
  - Первое нажатие клавиши достаёт оружие; повторное нажатие той же клавиши убирает его и садит на последнюю использованную турель; без турелей оружие просто убирается; клавиша без личного оружия в слоте по-прежнему выбирает турель.
  - Вход на турель с достатым оружием убирает его; возврат на место снова разрешает оружие; выход из машины снимает ровно выставленные блокировки, повторный вход работает.
  - Первое лицо: голова и руки скрыты у водителя и пассажира, руки на руле отсутствуют; после прицеливания пешком оружие в машине не остаётся с зумом; клавиши зума не работают, колесо зумит камеру.
  - Третье лицо, водитель: сидячие ноги, руль не крутится, торс играет покой/доставание/убирание/перезарядку/выстрел; `driver_gun_animation_type` меняет полнотельный набор.
  - Третье лицо, пассажир: сидячие ноги и голова, торс играет обычную анимацию оружия.
  - Смена ключей через `rs_car_reload` с повторным входом в пересозданную машину: политика и тип анимации применяются без перезапуска уровня.

### Этап 231: исправление поиска слотов и класс `all`

- Причина, по которой оружие не доставалось при разрешающей политике: `CCar` наследует `CInventoryOwner` ради багажника, и разрешённые слоты искались в `inventory()` машины, а не в инвентаре сидящего актёра. Маска разрешённых слотов всегда получалась нулевой, поэтому `INV_STATE_BLOCK_ALL` оставался на всех слотах и клавиши оружия не находили предмет. Теперь `AllowedWeaponSlots()` перебирает `OwnerActor()->inventory()` от `FirstSlot()` до `LastSlot()` и собирает биты только для базовых слотов ниже 16: маска `SetSlotsBlocked()` 16-битная, слоты 16 и выше ею не адресуются. Предмет из такого слота всё равно учитывается по своему `BaseSlot()`.
- В `personal_weapon_class` добавлен `all` — любое оружие, которое актёр может держать, включая нож, бинокль, RPG7, RG6 и огнемёт. Гранаты не являются `CWeapon` и в `all` не входят. Режимы `pistol` и `firearm` не изменились, неизвестный токен по-прежнему пишется в лог и сбрасывается в `pistol`.
- Проверка сборки: `RelWithDebInfo` и `Debug` для цели `xrGame` собираются и линкуются, `EXITCODE=0`. Игровая проверка за пользователем: достаётся ли оружие в режимах `pistol`, `firearm` и `all`.

### Этап 232: личное оружие больше не убирается сразу после доставания

- Причина: `CCar::UpdateCL()` каждый кадр принудительно вызывал `OwnerActor()->inventory().Activate(NO_ACTIVE_SLOT)`, если у актёра был активный слот. Это старая защита «в машине оружия нет»; после разблокировки слота она убирала только что достанутое личное оружие.
- Теперь принудительное убирание пропускается, когда активно именно личное оружие (`PersonalWeaponActive()`): политика разрешает его, турель не занята, а активный предмет проходит `IsPersonalWeaponItem()`. Посторонний активный предмет (детектор, неподходящее оружие) по-прежнему убирается, на турели и при `none` поведение не изменилось.
- Проверка сборки: `RelWithDebInfo` и `Debug` для цели `xrGame` собираются и линкуются, `EXITCODE=0`. Игровой прогон за пользователем.

### Этап 233: опция прицеливания в машине и руление водителя с оружием

- Причина застревания в прицеле: клавиша `kWPN_ZOOM` не доходила до инвентаря в машине, поэтому `CMD_STOP` не выходил из зума. Вход при этом оставался возможным через кадровую проверку `ProcessKeys()` (`IsActionKeyPressedInGame(kWPN_ZOOM)`), которая не знала про машину; зум, начатый пешком перед посадкой, тоже сохранялся.
- В `vehicles.ltx` добавлен `personal_weapon_aim` (по умолчанию `false`). При `false` вход в прицеливание запрещён на уровне `CWeapon::CanAimNow()` через `CActor::IsCarAimBlocked()`, поэтому правило действует для клавиш, геймпада и скриптов; уже активный зум снимается в `CCar::UpdateCL()` через `OnZoomOut()`. Отпускание клавиши прицеливания теперь всегда доходит до инвентаря, даже если вход запрещён. При `true` клавиши `kWPN_ZOOM*` работают как пешком; колесо мыши по-прежнему зумит камеру машины.
- Водитель от третьего лица с личным оружием больше не получает обычный торс-слой: `UpdateVehicleWeaponTorso()` для водительского места выходит сразу. Полнотельный набор `steering_idle_<type>_*` из `driver_gun_animation_type` теперь играет и циклы руления `steering_idle_<type>_ls/_rs` в `steer_Vehicle()`, поэтому водитель поворачивает с оружием в руках, а не замирает в idle. Пассажир по-прежнему получает торс-слой оружия.
- Проверка сборки не запускалась по правилу проекта: сборка выполняется только по явному запросу. Ручной чек-лист: при `personal_weapon_aim = false` в машине нельзя войти в прицел, а зум, начатый пешком, сбрасывается при посадке; при `true` прицел включается и выключается; водитель в третьем лице с оружием рулит и не переключается на стоячий торс; пассажир сохраняет прежнюю анимацию.

### Этап 234: пресеты подвески в `veh_base.ltx`

- Все 57 машин карпака переведены на два родителя `[wheels_params]:<wheels_base>,<suspension_preset>`; строки `suspension_distance`/`suspension_force_inc` из машин удалены. Движок читает список родителей через запятую, и при совпадении ключей побеждает последний родитель, поэтому wheels-база осталась первой, а пресет подвески — второй.
- В `veh_base.ltx` добавлены пять пресетов: `veh_base_suspension_soft` (0.20/50, 44 машины), `_long` (0.25/50, 5), `_low` (0.15/50, 1), `_sport` (0.20/90, 2), `_firm` (0.11/100, 5). Остальные `suspension_*` (`spring_factor`, `damping_factor`, `inertia`, `free_droop`) машины не переопределяли и продолжают наследовать из wheels-базы.
- `suspension_offset` во всех осях и калиперах равен нулю и оставлен в машинах; `bind_position_add` у `veh_kamaz_u_05` сохранён в его `[wheels_params]`. Проверено: во всех 57 файлах заголовок с двумя родителями корректен, ключей `suspension_distance`/`suspension_force_inc` в машинах не осталось. Сборка не запускалась по правилу проекта.

### Этап 235: прицел пассажира и переключение камеры

- В машине при активном личном оружии больше не скрывается обычный прицел: условие скрытия в `CHUDTarget` пропускает кадр, если активна турель или личное оружие. Без оружия и без турели прицел по-прежнему скрыт.
- Причина сброса пассажирской анимации: при переключении первого и третьего лица место пересобиралось и играло стандартную пассажирскую торс-анимацию; трекинг оружейного торса при этом мог считать старый бленд ещё играющим и не накладывал оружие заново.
- Теперь пассажир с активным личным оружием при пересборке места получает только сидячие ноги и голову, а торс остаётся за `UpdateVehicleWeaponTorso()` и не перезапускается. Дополнительно проверка «этот торс уже играет» учитывает состояние бленда: закрытый цикл сохраняет флаг `playing`, и раньше из-за этого оружие могло не накладываться заново. Без оружия пассажир получает прежнюю стандартную позу. Проверка сборки не запускалась по правилу проекта. Ручной чек-лист: пассажир с оружием многократно переключает 1-е и 3-е лицо — анимация оружия не сбрасывается; без оружия поза прежняя; при активном оружии в машине виден прицел, без оружия и турели — нет.

### Этап 236: доворот пассажира к направлению прицела

- Пассажир с активным личным оружием в третьем лице теперь смотрит туда, куда направлена камера: корпус доворачивается в поясе, голова добавляет недостающий угол. Ноги и таз остаются в сиденье, поэтому посадка не ломается.
- Угол берётся из направления камеры в локальных координатах сиденья (модель каждый кадр ставится по трансформу машины и места), ограничен 60° для корпуса и 30° для головы и плавно интерполируется. Включается только для пассажирского места, при активном оружии и только в третьем лице; на турели, в первом лице, без оружия и у водителя углы сходят в ноль. Поворот всей модели не используется: он вытащил бы ступни из сиденья.
- Для доворота добавлен отдельный коллбэк спины и установлен при пересборке визуала; головной коллбэк машины дополняет поворот остатком угла. Оружие следует за корпусом автоматически, потому что его мировая матрица строится из костей рук. Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с оружием в третьем лице ведёт камерой — корпус и голова плавно идут за прицелом; при развороте камеры больше чем на 90° модель упирается в предел; при убирании оружия, переходе в первое лицо и на турель поворот плавно возвращается в ноль; у водителя поведение не изменилось.

### Этап 237: покачивание HUD-оружия при посадке на бегу

- Причина: `mstate_real` пересчитывается только в `UpdatePlayerView()`, а в машине вызывается `UpdateEx()` машины. Сев в машину на бегу или в спринте, актёр сохранял прежнее состояние движения, и HUD продолжал играть слои ходьбы/спринта (`player_hud::UpdateMovementLayers` смотрит на `AnyMove()`), поэтому нарисованное личное оружие качалось даже на стоянке.
- При посадке в машину состояние движения теперь очищается (`mstate_wishful`/`mstate_real`), и HUD сразу получает уведомление о смене движения: базовый idle оружия и слои движения пересобираются под покой. Это происходит до пересборки позы места, поэтому на сидячую анимацию и на турель не влияет.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: сесть в машину на бегу с оружием в руках — HUD-оружие стоит неподвижно; сесть в спринте — оружие не в позе спринта; посадка шагом и с убранным оружием, а также выход из машины и ходьба после выхода работают как раньше.

### Этап 238: пули личного оружия не бьют собственную машину

- Добавлен ключ секции машины `personal_weapon_ignore_car_collision` (bool, по умолчанию `false`). При `true` пули, выпущенные сидящим в машине игроком, не сталкиваются с этой машиной и не наносят ей урона.
- Причина: дуло личного оружия находится внутри салона, а `parent_ignore_distance` у пули защищает только самого стрелка, не машину. Поэтому первый же выстрел из салона попадал в кузов своей машины. Для турелей такой проблемы нет: они передают ID машины как `weapon_id`, и этот случай уже отфильтровывался.
- Реализация: в `CBulletManager::test_callback` машина-цель пропускается, если её `Owner()` совпадает по ID с `parent_id` пули и у машины включён флаг. Проверка идёт только для пуль владельца места: выстрелы других стрелков и пули, выпущенные игроком снаружи, попадают в машину как обычно. Взрывы, ракеты и гранаты этот путь не проходят и параметром не управляются.
- В аддоне карпака ключ добавлен в `[m_car_base]` со значением `true`, поэтому его наследуют все машины.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: стрельба из личного оружия с водительского и пассажирского места не повреждает свою машину; выстрел снаружи по этой же машине наносит урон; другой стрелок попадает по машине; турель по-прежнему не бьёт машину-носитель; при `personal_weapon_ignore_car_collision = false` пуля снова попадает в свою машину.

### Этап 239: скрытый торс у пассажира с личным оружием в первом лице

- В первом лице HUD-оружие рисуется от камеры, а модель актёра внутри салона остаётся видимой. Голова и руки у неё уже скрывались, но торс оставался: при взгляде вниз из-за оружия выглядывал собственный корпус.
- Теперь при активном личном оружии в первом лице дополнительно скрывается торс — вся ветка `bip01_spine`, то есть корпус, шея, голова и руки. Ноги и сиденье остаются видимыми. Скрытие включается только вместе с HUD-оружием: без оружия в первом лице действуют прежние правила (голова, а у водителя ещё и руки), торс не трогается.
- Порядок обработки: сначала по реальным шее и плечам схлопываются голова и руки, затем весь верх тела сжимается в точку на поясе и скрывается рекурсивно — так одиночный скин-меш не растягивает вершины корпуса, когда масштаб кости обнуляется. На возврате в третье лицо ветка показывается рекурсивно первой, после чего голова и руки снова получают видимость по правилам места.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с достатым личным оружием в первом лице смотрит вниз — торса и рук не видно, видны только ноги/сиденье; переключение в третье лицо возвращает полное тело; без оружия в первом лице торс виден как раньше; у водителя с оружием торс также скрыт.

### Этап 240: место при входе по двери, через которую садится игрок

- Причина: место выбиралось по расстоянию от точки актёра до сидений. С открытой передней дверью и игроком у задней двери он садился назад, хотя входил через переднюю.
- Матрица закрытой двери вынесена из `SDoor::GetExitPosition()` в общий `SDoor::GetClosedDoorWorld()`: она следует за кабиной и использует позу закрытой створки, а не распахнутое полотно. Новый `SDoor::GetCollisionCenter()` возвращает центр `ExitCollisionBounds`, повёрнутый этой матрицей; если физической формы нет, берётся центр видимых границ створки, затем позиция петли.
- `CCar::GetEnterDoor()` сначала проверяет дверь под прицелом (`GetNearestDoor`): если она проходит `CanEnter`/`IsDistOfSight`, вход считается через неё. Иначе перебираются все входные двери и выбирается та, чей центр коллизии ближе к точке актёра. `CCar::Use()` запоминает дверь под прицелом один раз, потому что у `GetNearestDoor()` есть побочные эффекты (рекурсивные двери, багажник, перетаскивание), и передаёт её в `GetEnterDoor()`.
- `m_pending_seat` теперь считается `SelectEntrySeat()` от центра коллизии выбранной двери. У машины без дверей остаётся прежняя точка актёра; вне первого лица и без пассажирских мест по-прежнему выбирается водительское место.
- Проверка: 12 сценариев на стенде с моделью геометрии, включая исходный баг (дверь под прицелом спереди, игрок у задней двери), выбор задней двери, отказ двери по `CanEnter`/видимости, машину без дверей, третье лицо и отсутствие пассажирских мест. Отдельно подтверждено, что центр коллизии не зависит от угла открытия створки, а выбор по распахнутому полотну в этой геометрии увёл бы игрока назад. `Car.cpp` и `CarDoors.cpp` прошли синтаксическую проверку MSVC. Сборка движка и игровой прогон не запускались. Ручной чек-лист: открыть переднюю дверь, встать у задней и сесть через переднюю — игрок должен оказаться на переднем месте; повторить с задней дверью; проверить вход в первом лице и третьем.

### Этап 241: доворот пассажира отсчитывается от фактического положения торса

- Причина: доворот считался от «прямо», а стоячий прицельный клип торса на сидячих бёдрах сам поворачивает грудь примерно на 36° влево (голова при этом ещё на 8° левее груди). Доворот искал поворот, которого в позе нет: на цикле сидячих ног спина не поворачивается вообще, поэтому корпус оставался в прежней позе, и пассажир постоянно смотрел влево.
- Теперь цель корпуса — направление камеры, отсчитанное от фактического heading груди, а голова доводится от своего heading. Оба угла снимаются с костей при построении скелета: на `bip01_spine2` добавлен отдельный колбэк-измеритель (доворот спины к этому моменту уже применён, поэтому его вычитают), головной колбэк меряет до собственных доворотов. Клип меняется на выстрел и перезарядку, поэтому отсчёт обновляется каждый кадр, а не один раз при посадке.
- Ограничение ±60° относится к результирующему направлению груди, а не к величине доворота: иначе при rest около −36° корпус не смог бы смотреть вперёд.
- Отсчёт включается только когда доворот вообще работает (пассажирское место, третье лицо, активное оружие). Водителю он не нужен: циклы руления поворачивают торс специально, и отменять их нельзя. На пересборке визуала измеренные углы сбрасываются в «не готово», поэтому первые кадры после доставания оружия корпус плавно выпрямляется.
- Проверка на стенде: поза собрана из `steering_legs_idle`, `norm_torso_1_aim_1` и `head_idle_0` в конвенции движка (`mulA_43`, heading = `atan2(_31,_33)`). Без доворота грудь `−36.2°`, голова `−44.4°`. С доворотом корпуса `+36.2°` и головы `+8.2°` грудь и голова встают на `0.0°`, а при направлении камеры `−60/−30/0/+30/+60°` — ровно на те же углы. Замер по клипу без отдельного `head_idle_0` даёт близкие `−45.7°` и `+9.5°`, поэтому отсчёт и не привязан к конкретному клипу.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с оружием в третьем лице при взгляде вперёд сидит прямо, а не влево; камера влево/вправо — корпус и голова идут за прицелом до пределов; выстрел и перезарядка не сбивают позу; после убирания оружия и возврата в первое лицо поворот сходит на нет; у водителя руление не изменилось.

### Этап 242: дверь машины не завершает перезарядку

- Причина: `CActor::use_Holder()` безусловно вызывал `OnAnimationEnd(GetState())` у активного предмета в обеих ветках — и при входе в холдер, и при выходе из него. Обычное использование двери идёт тем же путём: снаружи `GEG_PLAYER_ATTACH_HOLDER` → `use_Holder(holder)` → `use_Vehicle(holder)`, из салона `GEG_PLAYER_DETACH_HOLDER` → `use_Holder(nullptr)` → `use_Vehicle(0)`. Дверь при этом только открывается, актёр остаётся на месте, но вызов всё равно выполнялся. Для состояния `eReload` это `CWeaponMagazined::OnAnimationEnd()`: он вызывает `ReloadMagazine()` и переводит оружие в `eIdle`, поэтому перезарядка мгновенно заканчивалась и магазин пополнялся — и снаружи, и из салона.
- Теперь анимация активного предмета принудительно завершается только при фактической смене холдера: `m_holder` до и после вызова различается. Именно в этот момент нужно доиграть начатую на ходу анимацию доставания или убирания, которую холдер заменяет своей позой. Дверь, багажник, `usable_bones` и пересадка холдер не меняют, поэтому перезарядка и выстрел продолжаются обычным темпом и заканчиваются своим таймером.
- Возвращаемое значение `use_Vehicle()` для этого не годится: из салона оно всегда `true`, даже когда дверь только открылась, а снаружи `true` при любом использовании машины.
- Посадка, выход и переход на турель по-прежнему завершают анимацию активного предмета: на турели и стационарном пулемёте HUD-оружие скрыто, и незавершённая анимация иначе осталась бы висеть.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: начать перезарядку и открыть дверь снаружи — перезарядка продолжается и заканчивается обычной анимацией; повторить из салона на двери и на багажнике; сменить место на первом лице во время перезарядки; выстрелить и сразу открыть дверь — выстрел не обрывается; вход в машину, выход и переход на турель по-прежнему завершают застрявшую анимацию предмета.

### Этап 243: `bind_position_add` не накапливается и применяется при `rs_car_reload`

- Причина накопления: `CCar::ApplyBoneBindOverrides` складывала смещения прямо в `CBoneData` общей модели. `CKinematics::Copy` делит `vecBones` между базой в `CModelPool` и всеми инстансами, поэтому каждый спавн машины (в том числе пересоздание из `rs_car_reload`) добавлял `bind_position_add`, `bind_direction_add`, `bind_mass*` и `bind_shape_*_add` ещё раз, а `ReloadUserData()` перечитывает только модельный ltx и кости не трогает. Второй эффект: `LL_GetBindTransform` считался по уже сдвинутой позе, поэтому повторные `bind_direction_add` могли менять направление смещения.
- Теперь при первом появлении визуала движок сохраняет исходные `bind_transform`, `shape`, `mass` и `center_of_mass` каждой кости (кэш по имени визуала), а перед каждым применением правок возвращает их. Все overrides всегда считаются от позы OGF, поэтому спавн второй машины той же модели и повторный `rs_car_reload` дают одно и то же значение. `m2b_transform` для рендера по-прежнему считается из исходной позы при загрузке OGF, так что смещение кости совпадает с её формой в физике.
- Причина «не подхватывается сразу»: `rs_car_reload` копирует в новую машину `saved_bones` и `flSavedData`, а `CCar::RestoreNetState` доверяет сохранённой позе колеса, если она в пределах `WheelLoadMaxSpawnDrift = 0.75 м`. Реальное изменение `bind_position_add` в этот допуск всегда попадает, поэтому shell строился по новой позе, но элемент колеса оставался на старой.
- Теперь факт перезагрузки модельного ltx (тот же `s_PendingUserDataReload`) на время `CPHSkeleton::Spawn` выставляет `ForceSpawnWheelPose`, и `RestoreAllElementSpawnLocalTransforms` ставит колёса в свежую спавн-позу вместо сохранённой. Остальное восстановление (поза кузова, двери, двигатель, свет, передача, здоровье и повреждения колёс) не меняется; при необходимости вызывается `ResolveLoadPenetration()`.
- Ограничение: один OGF имеет одну bind-позу на процесс, поэтому две одновременно живые машины с общим визуалом делят последнюю применённую позу. Для машин с разными настройками нужен отдельный визуал или клонирование костей на инстанс.
- Пересчёт скелета в `net_Spawn` перенесён ниже, сразу после применения overrides. Он не лишний: `SpawnInitPhysics` читает позы места водителя и пассажирских мест из инстансов костей (`m_sits_transforms`, `SeatTransform`) ещё до собственного пересчёта, а у нового инстанса кости начинаются с identity. Раньше пересчёт шёл до overrides и потому отдавал местам исходную позу OGF — после сброса к снимку это стало заметно, если `bind_*` заданы на кости места или её предках.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: задать `bind_position_add` и заспавнить машину — колесо смещается; изменить значение и выполнить `rs_car_reload` — колесо сразу на новом месте; повторить reload несколько раз и заспавнить машину заново — смещение не суммируется; заспавнить две машины одной модели — обе одинаковые; загрузить сейв с машиной — подвеска и повреждения восстанавливаются как раньше; проверить `bind_direction_add`, `bind_mass_add` и `bind_shape_*_add`, а также посадку в машину, если `bind_*` заданы на кости места.

### Этап 244: MP-синхронизация активной турели и выравнивание форматов машин

- Задача: персональное оружие водителя и пассажиров (`4ff4c37bbe`) уже работает у владельца, но у остальных клиентов не было активной турели: `AnyTurretActive()` у наблюдателя оставался `false`, поэтому `PersonalWeaponPoseWanted()` включал позу с оружием, а у владельца на турели — нет. Позы расходились, а стрелок на чужой машине не вставал на место турели.
- Найдены две рассинхронизации формата. `CCar::SyncRead` читал `health`, `fuel`, двери и колёса, а `CCar::SyncWrite` их не писал, поэтому счётчик физического снимка читался со сдвигом и давал `BEER`. `CSE_ALifeCar::SyncWrite` писал полное состояние, а `CSE_ALifeCar::SyncRead` читал только базу. Пары перекрёстные: `CCar::SyncWrite` читают и `CCar::SyncRead` на клиенте, и `CSE_ALifeCar::SyncRead` на сервере; `CSE_ALifeCar::SyncWrite` на клиенте читает `CCar::SyncRead`. Поэтому теперь все четыре функции описывают один формат: флаги (`Engine`, `Light`), `Owner`, `Transmission`, `Seat`, `Turret`, `health`, `fuel`, двери (`u16` + `u8` + `float`), колёса (`u16` + `float`), физический снимок (`u16` + `vec3` + 4 байта кватерниона на элемент). Размер пакета считается как `25 + 5·D + 4·W + 16·N` и проверяется отладочным лимитом 255 байт.
- Активная турель передаётся одним байтом: `0` — ничего не выбрано, `1..N` — индекс в `m_car_weapons` плюс один. `CCar::ActiveTurretWire()` пишет значение в отчёт владельца и в runtime-пакет; у listen-хоста, который сам управляет машиной, `CCar::shedule_Update()` дополнительно переносит его в `CSE_ALifeCar::Turret`, потому что клиентского события состояния у него нет. `CCar::ApplyRemoteTurret()` на чужой машине включает ровно эту турель и гасит остальные. Индекс вне диапазона означает «все выключены»: сервер хранит значение как сообщил владелец и не сверяет его со списком, потому что у него нет разобранных турелей. Смена места и выход сбрасывают турель (`m_net_turret`, `CSE_ALifeCar::Turret`), иначе она осталась бы включённой у следующего игрока или у пустой машины.
- Наведение и выстрел остаются у владельца: блок наведения в `CCar::UpdateEx()` выполняется только при `IsMyCar()`, поэтому чужой клиент не поворачивает ствол своей камерой. На удалённой машине турель нужна только для позы стрелка, `AnyTurretActive()` и корректного `PersonalWeaponPoseWanted()`.
- Серверный runtime-объект без актёра не симулирует урон, поэтому его собственные здоровье, топливо, двери и колёса остаются на состоянии спавна. Теперь он запоминает последний отчёт владельца (`m_net_state`) и публикует именно его; пока отчёта не было, публикуются живые значения, которые и есть состояние спавна. Без этого чужие клиенты получали бы устаревшие данные после первого же пакета.
- Персональному оружию отдельные поля машины не нужны: активный слот актёра уже передаётся в `CActor::net_Export()` и применяется в `net_Import_Base()`, поэтому у наблюдателя достаётся тот же предмет, а поза (`PersonalWeaponPoseWanted()`, `UpdateVehicleWeaponTorso()`, `UpdatePassengerLook()`) считается от синхронизированного состояния. `ApplyWeaponPolicy()` на чужом актёре намеренно ничего не блокирует (`CActor::SetWeaponHideState()` работает только для управляемого актёра), так что локальные ограничения не ломают чужую позу.
- Ограничения: направление ствола, боезапас и fire-состояние турели по сети не передаются; dedicated-сервер по-прежнему не рассылает `M_UPDATE_OBJECTS`.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: два клиента на listen-сервере, один садится пассажиром и берёт пистолет — второй видит оружие и ту же сидячую позу; первый переходит на турель — у второго актёр встаёт на турель и оружие убирается; первый возвращается на место — поза с оружием восстанавливается; выход из машины гасит турель у всех; стрельба и наведение на чужом клиенте не двигают ствол; в debug-сборке ни одна машина не пишет `BEER` и не превышает 255 байт.

### Этап 245: третьеличный прицел пассажира с личным оружием

- Причина: `CWeapon::ZoomHideCrosshair()` не скрывает прицел только для камеры взгляда `eacLookAt`. В машине активна камера машины, поэтому при `personal_weapon_aim = true` пассажир входил в зум и терял прицел, хотя камера остаётся третьеличной. Поза тоже не реагировала: `CActor::UpdateVehicleWeaponTorso()` всегда брал idle места (`_aim_1`).
- Новый `CActor::IsThirdPersonAimView()` отвечает, целится ли игрок в третьем лице: в машине это пассажирское место на любой камере, кроме первого лица (`!Car->HUDView() && !Car->IsDriverSeat()`), пешком — прежняя `active_cam() == eacLookAt`. `ZoomHideCrosshair()` теперь спрашивает его вместо прямой проверки камеры, поэтому в первом лице пассажира и у водителя прицел при зуме по-прежнему скрывается.
- В ветке `eIdle`/`eSafemodeSwitch` пассажирский торс выбирает `TorsoSet->zoom` (`_aim_0`), когда `Weapon->IsZoomed()` и клип существует, иначе остаётся прежний `moving_safemode`/`moving[eIdle]`. Это та же пара, что у пешего актёра: `zoom` вместо `moving` при зуме и `attack_zoom` на выстреле. Водитель не затронут: `IsThirdPersonAimView()` его не считает (у него ранний выход на полнотельную рулёжную позу), поэтому прицел при зуме у него скрывается в любом виде, как раньше.
- Доворот корпуса к камере (этап 241) тогда не менялся: rest-углы снимаются со скелета каждый кадр, поэтому смена клипа на `_aim_0` учитывается автоматически. Ось доворота в зуме уточнена в этапах 246–247.
- `personal_weapon_aim = false` сохраняет прежнее поведение: зум в машине не входит, прицел и позы не меняются.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с пистолетом и `personal_weapon_aim = true` в третьем лице входит в зум — прицел остаётся, торс переходит на прицельный клип, при выходе из зума возвращается idle; доворот к камере не сбивается; в первом лице прицел при зуме скрыт; у водителя поведение прежнее; при `personal_weapon_aim = false` зум по-прежнему не входит.

### Этап 246: ствол пассажира смотрит в перекрестие при зуме

- Причина: при зуме корпус доворачивался так, чтобы **грудь** смотрела на камеру (этап 241). Прицельный клип держит оружие на несколько градусов внутрь от груди, поэтому вместе с грудью на камеру поворачивался и ствол, но ствол вставал чуть левее перекрестия. В обычном положении с опущенным оружием этот угол незаметен, а в зуме ствол поднят и ошибка видна.
- Теперь при `Weapon->IsZoomed()` опорой для доворота служит не rest груди, а rest ствола: направление берётся из `XFORM().k` активного оружия (его трансформ `CWeapon::UpdateXForm()` строит по костям кистей, то есть это ровно та ось, по которой рисуется ствол), переводится в оси модели и очищается от уже применённого `VehicleLookBodyYaw`. Так корпус доворачивается на угол, при котором ствол совпадает с камерой, а не грудь.
- Голова по-прежнему доводится до камеры по своему rest (`VehicleLookHeadRest`), поэтому лицо остаётся на прицеле, даже если rest головы и ствола немного расходятся. Ограничения ±60° корпуса и ±30° головы не менялись.
- Без зума (обычное положение оружия) доворот остаётся по груди, как в этапе 241: там важно, куда смотрит корпус и голова, а не ось опущенного ствола.
- Трансформ оружия читается из прошлого кадра (скелет в салоне строится после обновления позы), но `VehicleLookBodyYaw` к этому моменту хранит именно то значение, с которым этот скелет собран, поэтому rest считается точно; смена клипа и перехода в зум сглаживаются существующим `angle_lerp`.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с пистолетом/винтовкой и `personal_weapon_aim = true` в третьем лице входит в зум — ствол смотрит точно в перекрестие при взгляде прямо и при повороте камеры влево/вправо до упора; голова продолжает смотреть в прицел; выход из зума возвращает прежний доворот по груди; у водителя и в первом лице ничего не изменилось.
- Подход отменён в этапе 247: доворот корпуса по стволу разворачивал пассажира вправо относительно камеры.

### Этап 247: в зуме поворачивается оружие, а не корпус

- Причина: этап 246 доворачивал корпус так, чтобы с камерой совпал **ствол**. Прицельный клип держит оружие на несколько градусов внутрь от линии груди, поэтому для совпадения ствола с перекрестием корпус приходилось разворачивать на этот же угол в сторону. Голова при этом оставалась на камере, и пассажир выглядел повёрнутым вправо относительно того, как он сидит без зума.
- Теперь доворот корпуса снова считается по груди (этап 241), а расхождение ствола с перекрестием убирает само оружие: в зуме нарисованная модель поворачивается вокруг своей вертикальной оси на угол между стволом и линией груди. Угол снимается в осях сиденья с того же трансформа оружия, по которому движок рисует и стреляет в третьем лице, и сравнивается с линией груди (`VehicleLookBodyYaw + VehicleLookChestRest`); поправка плавная, ограничена ±20° и сходит на нет при выходе из зума и при переходе на турель, к водителю или в первое лицо. Хранится она в `CActor::VehicleLookWeaponYaw`, применяется в `CWeapon::UpdateXForm()` к world-трансформу после штатного построения по костям кистей, поэтому камера, корпус и голова не меняются, а ствол встаёт в перекрестие.
- Поправка считается по измерению с последнего построенного трансформа оружия: из heading ствола вычитаются уже применённые доворот корпуса и поворот оружия (`VehicleLookWeaponYawApplied` пишет сам `CWeapon::UpdateXForm()`), поэтому получается постоянное расхождение ствола и линии груди в текущем клипе. Цель абсолютная: кадр, в котором оружие не перерисовывалось, повторяет тот же угол и не добавляет смещение ещё раз. Смена клипа, вход и выход из зума сглаживаются `angle_lerp` с той же скоростью, что и доворот корпуса.
- Побочный эффект: в зуме модель оружия повёрнута в кистях на несколько градусов относительно линии рук. Это меньше заметно, чем разворот всего корпуса, и исчезает вместе с зумом. Без зума оружие не поворачивается.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с пистолетом/винтовкой и `personal_weapon_aim = true` в третьем лице входит в зум — ствол смотрит в перекрестие при взгляде прямо и при повороте камеры до упора; корпус и голова остаются в том же положении, что и без зума, и пассажир не разворачивается в сторону; выход из зума возвращает оружие в кисти без рывка; у водителя, на турели и в первом лице ничего не изменилось.
- Подход отменён в этапе 248: поворот одного оружия оставлял его выкрученным между неподвижных кистей.

### Этап 248: в зуме поворачиваются руки, а не оружие само по себе

- Причина: этап 247 поворачивал только модель оружия, кисти оставались на месте, и оружие заметно выкручивалось в руках — движение читалось как артефакт, хотя ствол и попадал в перекрестие.
- Теперь на тот же угол поворачиваются руки. В сидячей позе на ключицы (`bip01_l_clavicle`/`bip01_r_clavicle`) вешается `CActor::VehicleArmCallback`: он поворачивает обе кости вокруг вертикальной оси модели, сохраняя позицию сустава. Кисти и предплечья уходят вместе с ключицами, а оружие строится по костям кистей, поэтому остаётся в руках и поворачивается вместе с ними. Корпус и голова не двигаются, ствол встаёт в перекрестие.
- Угол хранится в `CActor::VehicleLookArmYaw`, применяется callback'ом (он же пишет фактически применённый `VehicleLookArmYawApplied`) и считается в `CCar::UpdatePassengerLook()` как разница между линией груди и rest ствола: из heading ствола вычитаются уже применённый доворот корпуса и поворот рук. Цель абсолютная, кадр без перерисовки оружия не добавляет смещение повторно; поправка плавная, ограничена ±20° и сходит на нет без зума, на турели, у водителя и в первом лице.
- Ключицы сбрасываются в `CActor::ResetCallbacks()` и `CActor::SetCallbacks()`, поэтому после выхода из машины руки снова ведёт только клип, а не остаточный угол.
- Побочный эффект: в зуме плечи и кисти немного уходят в сторону вместе со стволом. Это движение рук, а не разворот тела, и оно исчезает вместе с зумом. Без зума руки не поворачиваются.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: пассажир с пистолетом/винтовкой и `personal_weapon_aim = true` в третьем лице входит в зум — ствол смотрит в перекрестие при взгляде прямо и при повороте камеры до упора, оружие остаётся в кистях и не выкручивается; корпус и голова не разворачиваются в сторону сильнее, чем без зума; выход из зума возвращает руки в клип без рывка; у водителя, на турели и в первом лице ничего не изменилось.

### Этап 249: детектор артефактов на машине

- Детектор из слота устройства (`DEVICE_SLOT`) можно закрепить на машине и пользоваться им так же, как в руках. Модель остаётся HUD-вариантом (`..._hud`), но рисуется в мире; обнаружение артефактов, батарея, звуки и экранные метки берутся из обычного предмета и не дублируются. Игровая логика `CCustomDevice`/`CCustomDetector` не копировалась: предмет остаётся в слоте устройства, а отдельный HUD-предмет машины (`CarHudItem`) даёт модели `HudItemData()`, поэтому `shedule_Update`, расход батареи и `IsWorking()` работают штатно. В слоты рук (`m_attached_items`) детектор не попадает.
- Модельная секция `[car_definition]` получила ключи `detector_bone` (обязательный, включает крепление), `detector_offset` (смещение от кости в осях модели) и необязательный `detector_rotation` (`pitch, yaw, roll` в градусах, как у `driver_direction`/`passenger_direction`). Без ключа `detector_bone` крепление выключено; при ненайденной кости в лог пишется предупреждение, машина спавнится без него. Масштаб пока не поддерживается.
- Крепление статичное: берётся позиция кости плюс смещение, ориентация — от `XFORM()` машины и `detector_rotation`, а живой поворот кости игнорируется. Поэтому руль, двери и анимации кости не вращают детектор.
- Каждый кадр `CCar::UpdateDetectorTransform()` пересчитывает мировой трансформ крепления и обновляет отдельный HUD-предмет (`attachable_hud_item::update(true)`), который подменяет `m_item_transform` через `player_hud::ToHud()`. Костевые колбэки 2D/3D-UI по-прежнему работают в камера-относительном пространстве, а стрелка и метки `CAdvancedDetector`/`CEliteDetector` берут мировой трансформ крепления через `GetWorldHudTransform()` и откатываются на `m_item_transform`, только если крепления нет (детектор в руках).
- Трансформ выставляется сразу при монтаже, до первого `UpdateEx`, чтобы не было кадра с identity-матрицей.
- HUD-проход не рисует модель (`need_renderable() == false` при монтаже), иначе была бы вторая копия у камеры. Машина рисует её в обычном проходе сцены (`CCar::renderable_Render()`), по образцу `CCarDriverHands::Render`; только при `PHASE_NORMAL`. Поэтому детектор виден и в первом, и в третьем лице и остаётся на машине, пока камера облетает её.
- Кнопка детектора (`kDETECTOR`, та же, что пешком) достаёт и убирает его; доступна и водителю, и пассажирам. Переключение мгновенное: отдельный HUD-предмет создаётся без `attach_item`, включается `eIdle` и `TurnDetectorInternal(true)`; снятие — `eHidden` и освобождение HUD-предмета. Анимация рук и camera-rig для мировой модели отключены в `attachable_hud_item::anim_play`, поэтому личное оружие остаётся в руках и не реагирует. Источник — предмет из `DEVICE_SLOT` актёра.
- Гварды в `CCustomDevice` не дают машине и HUD мешать друг другу: `can_be_attached()` возвращает `false` при монтаже, `CheckCompatibility()` возвращает `true` (доставание личного оружия и перезарядка не прячут детектор), `HideDetector()` игнорирует запросы скрытия от PDA и аниматоров, а `PlayAnimIdle`, `UpdateVisibility`, `UpdateHudAdditonal`, `On_H_B_Independent`, `OnMoveToRuck` и `NeedMovementBlend` учитывают монтаж; инерция рук не накладывается.
- Для закреплённого детектора `PlayAnimIdle` не выходит сразу, а проигрывает `anm_idle`: корпус появляется уже открытым, без кадра с закрытой/случайной позой и без анимации доставания. Движения и зум в машине к анимации детектора не применяются.
- `CCustomDetector::shedule_Update` получает модель через переопределённый `CCustomDevice::HudItemData()` (отдельный предмет машины), поэтому батарея обрабатывается как в руках; при нуле заряда он выключается штатно. Признак «экипирован» определяется наличием `HudItemData()`, а не слотом рук `attached_item(1)`, поэтому расход батареи одинаков в машине и в руках, а детектор в рюкзаке её не тратит. Дозиметр и прочие устройства слота не поддерживаются — монтируются только `CCustomDevice`.
- Панель элитного/научного детектора больше не рисуется HUD-проходом: у закреплённого предмета `attachable_hud_item::render_item_ui_query()` возвращает `false`, поэтому HUD не создаёт камера-относительную копию. Вместо этого R4 после `r_dsgraph_render_sorted(false)` вызывает новый `CHUDManager::RenderWorldItemUI` с мировыми view/project; `CUIArtefactDetectorElite::GetUILocatorMatrix` берёт мировой трансформ детектора через `GetWorldHudTransform`, а не `m_item_transform`. Панель и метки совпадают с моделью и не двигаются при вращении камеры. Панель видна и в первом, и в третьем лице: базовая проверка мирового предмета (`CHudItem::render_item_3d_ui_query()`) больше не требует `GetHUDmode()`, поэтому третьеличная камера машины не скрывает панель научного детектора (у элитного своя проверка `IsWorking()`, у предметов в руках условие прежнее). Маркеры артефактов на закреплённом детекторе тоже считаются от крепления: радар ориентируется по направлению детектора (heading машины и `detector_rotation`), а не по камере, поэтому метки поворачиваются вместе с машиной. В руках радар по-прежнему ориентирован по камере.
- Свет простого детектора переключается в мировой режим (`set_hud_mode(!UsesWorldHudModel())` в `setup_internals` и `update()`), поэтому подсветка и вспышки светят из точки крепления, а не из камеры. `attachable_hud_item::setup_firedeps` переводит позиции в мир через `m_parent->ToWorld`.
- Снятие происходит при выходе из машины (`detach_Actor`), уничтожении машины (`net_Destroy`, деструктор), перемещении предмета в рюкзак или другой слот, смене предмета в `DEVICE_SLOT` и уничтожении детектора. Пересадка между местами внутри машины крепление не снимает. `ForgetDetectorMount()` разрывает связь в обе стороны, чтобы не осталось висячего указателя.
- Деструктор `CCustomDevice` снимает у предмета машины ссылку на родительский HUD-предмет (под проверкой, что `g_player_hud` ещё существует), поэтому уничтожение детектора или выгрузка уровня не оставляет висячего `m_parent_hud_item`, на который позже смотрит `HudItemData()`.
- После save/load крепление не восстанавливается: детектор снова достаётся кнопкой; состояние предмета и заряд батареи сохраняются как обычно. В MP крепление локальное — другие клиенты не видят детектор на машине и не получают его UI.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: ночная сцена с артефактами; достать детектор в машине в первом и третьем лице — модель на месте крепления сразу в открытом состоянии, метки и панель работают и видны в обоих видах, вторая копия у камеры не появляется, панель не уезжает при повороте камеры, а метки поворачиваются вместе с машиной; в машине и в руках заряд батареи убывает одинаково, а в рюкзаке не тратится; повторить с личным оружием в руках — оружие остаётся в одной/двух руках, рука не проигрывает доставание и левый IK не пропадает; покрутить руль и открыть двери — детектор не вращается и не уезжает; переключить камеру и облететь машину — модель и панель остаются на машине; достать/убрать кнопкой и пересесть на другое место; достать личное оружие и перезарядиться — детектор не пропадает; дождаться нуля батареи; выйти из машины — детектор снимается и снова работает в руках; сохраниться/загрузиться — крепление не восстанавливается, предмет и заряд на месте; сменить детектор в слоте и выбросить его; уничтожить машину; проверить с включённым и выключенным HUD.

### Этап 250: колея травы без контактов и по колёсам

- Кэш последней колее теперь применяется при любом отсутствии свежих контактов, а не только при выключенной физике: если колесо на кадр потеряло землю (машина легла на корпус, колесо проехало по проходимому материалу, контакты моргнули), бокс больше не исчезает — он переиспользуется, пока машина стоит в пределах 0.5 м и примерно 8° от позы, в которой был построен. Автомобиль с живой физикой, но без контактов и без совпадения позы по-прежнему не даёт бокса: в воздухе или на боку он ничего не приминает.
- Резервный бокс машины с выключенной физикой больше не строится по габаритам модели. Он строится по костям колёс: центр ступицы — bind-форма колеса через `XFORM()` текущей позы, земля под колесом — `hub.y` минус текущий радиус шины, размах — проекция ступиц на горизонтальные вперёд/поперёк машины. Отступы те же, что у контактного бокса (`max(0.15, 0.35·R)`), и те же расширения 0.1 м по ширине и 0.5 м по длине. Поэтому у машины с башней, зеркалами или свесами колея заметно уже кузова. Bind-поза выбрана, чтобы бокс следовал за трансформом машины даже когда элементы физики устарели (машину переместили при выключенной физике); радиус берётся текущий, поэтому ломаное колесо с уменьшенным цилиндром тоже даёт реальную землю.
- Габариты модели остались последним резервом, только если у машины нет пригодных костей колёс (пустой `m_wheels_map` или кость вне `bones_bind_forms`). Зонд вниз и расширения 0.1/0.5 м у этого варианта прежние.
- Инспектор различает три источника: жёлтый — свежие контакты, зелёный с пометкой `wheels` — кости колёс, голубой с пометкой `visual` — габариты модели. Подпись с шириной, длиной и коэффициентом прижатия прежняя.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: проехать по траве и сверить жёлтый бокс со следом; остановиться, не глуша двигатель, и заехать на бугор/лечь на корпус — бокс не должен мигать и прыгать на кузов; заглушить двигатель на ровной траве — форма колеи должна сохраниться; загрузить сейв с уже припаркованной машиной — должен появиться зелёный бокс по колёсам, уже кузова, в том числе у машин с турелью; переместить машину с выключенной физикой — зелёный бокс должен поехать вместе с ней; машина в прыжке новых следов не оставляет; выключить приминание травы — слой пуст.

### Этап 251: ревизия рук водителя на руле

- Фактор поворота руля теперь ищется по имени реально выбранной кости (`<кость>_factor`), а не по строке из конфига. Если `driver_hands_bone` не найдена в модели и руки падают на `steer`-кость машины, прежний код читал фактор по имени по умолчанию и шёл без фактора — хваты уезжали относительно обода тем сильнее, чем больше угол. На машинах, где имя кости совпадает с конфигом, поведение не меняется.
- `RootByGroup` инициализируется `BI_NONE`, а не нулём: `BI_NONE` не равен нулю, и модель руки без какой-то группы пальцев принимала корневую кость скелета за корень пальца, ломая оси сгиба остальных пальцев.
- `Destroy()` очищает `FingerBoneGroup`/`FingerBoneRoot` вместе с остальными данными модели: после удаления или неудачной загрузки в объекте не остаётся индексной карты чужого скелета.
- `Hide()` больше не сбрасывает состояние позы и лэтчи передач, а только прекращает отрисовку. Раньше кадр, скрытый по другой камере, достатому личному оружию или турели, ронял `GearShiftActive`/`GearShiftWasHeld`, и после возврата переключение на всё ещё удержанной кнопке запускало повторный проезд руки к рычагу.
- `WheelNormal` проверяется перед `normalize()`: вырожденная матрица руля даёт запасную ось вместо NaN в дуге подъёма. `Out.normalize()` в полюсе локтя заменён на `normalize_safe()`.
- Скелет машины по-прежнему считается до чтения хватов (руль и рычаг позятся колбэками, рендер-батч идёт позже в этом кадре), но без `CalculateBones_Invalidate()`: скелет в прошлом кадре считался, точный расчёт всё равно выполняется, а инвалидация лишь заставляла пересобирать bbox каждый кадр.
- `ResolveSection()` кэширует ответ по секции HUD аутфита и секции `g_player_hud`: при езде она вызывается каждый кадр, а `line_exist`-проверки нужны только на смене снаряжения.
- Метка кадра расчёта скелета машины инициализируется `u32(-1)` в объявлении поля, `Load()` и `Destroy()`: при первом кадре после загрузки она заведомо не совпадает с текущим кадром, и руки не читают хваты из скелета, который ещё ни разу не считался в этом состоянии.
- `LastGearLocal`/`ModelToGrip` пишутся только при наличии кости рычага; проверка кинематики машины перенесена до `ApplyBindPose`/`ApplyShoulderWidth`, чтобы не считать bind-позу впустую при невалидной машине.
- Сборка не запускалась по правилу проекта. Ручной чек-лист: у машины с фактором руля и нестандартным именем кости хваты не уезжают от обода на полном выкруте; на машине без кости рычага поведение рук прежнее; переключение передачи с удержанием кнопки не даёт повторного проезда к рычагу, если на кадр переключиться на третье лицо или достать оружие; пальцы не выворачиваются на штатной модели руки.

### Этап 252: закрытая дверь с `no_deactivate` сохраняет коллизию

- По умолчанию поведение прежнее: закрытая дверь удаляет свой физический лист и петлю, а её визуальная поза удерживается коллизией кузова. Такая дверь остаётся проходимой для персонажа и открывается только по действию игрока.
- Для двери с `no_deactivate = true` закрытый лист больше не удаляется: он прикрепляется к кузову жёсткой связью, поэтому сохраняет собственную коллизию, но не может отъехать от удара, тряски или веса персонажа. Дверь открывается только явным действием (использование, вход/выход, скрипт, взрыв), при этом жёсткая связь снимается, петля восстанавливается в закрытой позе и дальше работает как обычная.
- Лист фиксируется только когда действительно дошёл до закрытого положения (допуск около 7 градусов). Если дверь застряла или ещё движется, закрывающий мотор продолжает работать до 2.5 секунды; если за это время зафиксировать лист не удалось, дверь переходит на старое поведение без коллизии, чтобы застрявшая створка не держала физику.
- Зафиксированный лист не входит в дополнительную коллизию салона для персонажа: его собственная коллизия уже покрывает проём, и второй слой только запечатывал бы дверь.
- При сохранении и загрузке открытая дверь по-прежнему загружается открытой, а закрытая с `no_deactivate` восстанавливается в закрытой позе и снова фиксируется, не «улетая» от кузова. При синхронизации в MP дверь, которую перевели из закрытой в открытую, сначала освобождается, затем получает обычную петлю.
- Сборка выполнялась: `xrGame` собран в Debug и RelWithDebInfo. Ручной чек-лист: у машины с `no_deactivate = true` закрытая дверь не проминается и не открывается от удара или нажатия персонажем, но открывается и закрывается использованием; при спящей машине персонаж упирается в закрытую дверь, а не проходит сквозь неё; открытая дверь не мешает выходу; после сохранения и загрузки закрытая дверь стоит на месте, открытая остаётся открытой; у машины без `no_deactivate` поведение полностью прежнее; взрыв и удаление машины не оставляют ошибок физики; при застревании створки более 2.5 секунды она переходит на старое поведение.

### Этап 253: дверные ключи можно задать на всю машину

- `no_deactivate` теперь читается и из таблицы `[doors]`, а значит и из её родителя `[veh_base_doors]`, как значение по умолчанию для всех дверей машины. До этого ключ работал только в секции конкретной кости (`[left_door]`, `[back_door]` и т. п.), поэтому строка в `[veh_base_doors]` ни на что не влияла: закрытые двери продолжали удалять коллизию и оставались проходимыми для персонажа.
- Тем же способом из `[doors]` читаются `use_distance`, `non_enterable`, `non_exitable`, `spring_loaded`, `broken_door_handle`, `lamba_door` и `exclusive_group`. Раньше эти ключи работали только в секции кости, и строка в `[veh_base_doors]` игнорировалась. Значения по умолчанию прежние: дистанция использования `3`, все флаги `false`, группа пустая.
- Секция кости по-прежнему важнее глобального значения: любой из ключей можно переопределить для одной двери (например, `no_deactivate = false` или свой `exclusive_group`). Общий `exclusive_group` с непустым значением означает, что все двери машины относятся к одной группе и не открываются одновременно.
- Без ключей поведение прежнее. Встроенные `engine_door`-створки (капоты, сдвижные двери PAZ) в список дверей машины не входят и общими ключами не затрагиваются.
- Физические параметры кости/шарнира (`linear_factor`, `angular_factor`, `linear_limit`, `angular_limit`, `linear_scale`, `angular_scale`, `joint_vel`, `joint_force`, `joint_axis`, `return_force`, `return_damping`, `engine_door`, `headlight_hideaway`) остаются только в секции кости: они описывают конкретный шарнир, а не поведение двери.
- `pos_open_invert` больше не читается: сторона открытия вычисляется по геометрии створки. Ключ удалён из конфигов машин (в том числе из `veh_base_front_door` и `veh_base_back_door`).
- Сборка выполнялась: `xrGame` собран в Debug и RelWithDebInfo. Ручной чек-лист: машина с `no_deactivate = true` в `[veh_base_doors]` имеет непроходимые закрытые двери и открывает их использованием; `no_deactivate = false` в секции одной двери возвращает ей старое поведение; `use_distance`/`spring_loaded`/`non_enterable` из `[veh_base_doors]` действуют на все двери и переопределяются секцией кости; машины без ключей не изменились.

### Этап 254: толчок закрывающейся двери не отключает `no_deactivate`

- Если дверь с `no_deactivate` оттолкнули, пока она закрывалась (или в первую секунду после касания закрытого положения), она больше не переходит на старую схему. Раньше попытка зафиксировать створку не удавалась, пока та была отведена от закрытой позы; через 2.5 секунды срабатывал откат `DeactivateLegacy()`, и лист терял коллизию — дверь закрывалась как обычная.
- Теперь отведённая от закрытого положения створка считается не «застрявшей», а прерванным закрытием: дверь возвращается в состояние закрытия, закрывающий мотор доводит её до упора, и фиксация повторяется при достижении закрытой позы. Отход определяется по углу петли: если он больше двух углов фиксации (примерно 14°), створка считается отведённой; небольшой люфт у упора откатом не считается. Из состояния закрытия такую дверь по-прежнему можно открыть использованием — это обычное прерванное закрытие.
- Откат на старую схему остался только для случая, когда створка уже стоит в закрытом положении, но прикрепить её нельзя (тела ещё не зарегистрированы в мире или недоступен родительский элемент), чтобы такая дверь не держала физику бесконечно. Дверь, упёршаяся в препятствие, ведёт себя как обычная закрывающаяся: мотор продолжает прижимать створку, пока препятствие не уйдёт.
- Сборка выполнялась: `xrGame` собран в Debug и RelWithDebInfo без ошибок. Ручной чек-лист: закрывающуюся дверь с `no_deactivate` толкают персонажем или другой машиной — она откатывается, затем снова закрывается и остаётся непроходимой; повторные толчки не переводят её в проходимое состояние; дверь, отведённую в первую секунду после закрытия, мотор возвращает и фиксирует; обычная дверь без `no_deactivate` по-прежнему отключается после закрытия.

### Этап 255: дверь фиксируется сразу при касании упора

- Дверь с `no_deactivate` теперь фиксируется в том же кадре, когда створка дошла до закрытого упора, а не через секунду. Раньше после касания упора была секунда, в течение которой створка оставалась обычным динамическим телом: её можно было отжать или толкнуть, и только потом срабатывала фиксация.
- Мгновенная попытка не отменяет проверки `Latch()`: фиксируется только створка, которая уже в пределах допуска к закрытой позе и чьи тела зарегистрированы в мире. Если створка упирается в персонажа или препятствие, фиксация не проходит, и дверь продолжает прижимать, как обычная закрывающаяся; как только створка доходит до упора, попытка повторяется каждый шаг.
- То же самое действует, когда дверь захлопывает физика (удар, столкновение), а не мотор закрытия: створка у упора фиксируется сразу.
- Секунда осталась страховкой: если мгновенно зафиксировать нельзя, дверь держит закрывающий мотор и повторяет попытку; откат на старую схему по-прежнему возможен только для створки, стоящей у упора, которую не удаётся прикрепить (тела не в мире или нет родительского элемента). Обычные двери без `no_deactivate` не изменились — они по-прежнему отключаются через секунду после закрытия.
- Сборка выполнялась: `xrGame` собран в Debug и RelWithDebInfo без ошибок. Ручной чек-лист: дверь с `no_deactivate` закрывается и сразу становится непроходимой, отжать её в момент закрытия уже нельзя; закрытие на персонажа не фиксируется, пока он в проёме, и фиксируется после того, как створка дошла до упора; открытие использованием после фиксации работает; обычная дверь закрывается и отключается как раньше.

### Этап 256: старые сохранения с деактивированными дверями не подбрасывают машину

- Старая схема дверей при закрытии уничтожала тело створки, поэтому в сохранении для неё записывались нулевые позиция и кватернион: `get_State()` для неактивного элемента выходит до чтения тела. В схеме с `no_deactivate` тело створки остаётся живым, и при загрузке `set_State()` применял эти нули — створка уезжала в начало координат (или в угол диапазона старого q8-квантования) с единичным поворотом.
- Из-за этого `GetActiveElementBounds()` и `ResolveLoadPenetration()`/`RestoreServerPose()` строили активационный бокс по кузову и уехавшей створке: коробка вырастала до сотен метров, а её выталкивание из рельефа давало большой прирост по Y, который переносился на всю машину — машина оказывалась высоко в воздухе. В лог при этом писалось предупреждение `degraded saved element range`.
- Теперь при загрузке сохранения закрытая створка с `no_deactivate` до расчёта габаритов и до повторного включения шарниров возвращается на закрытый упор: уже зафиксированная — через `SnapLatchedPose()`, ещё не зафиксированная — через `SnapLeafToClosedPose()` с последующей фиксацией `Deactivate()`. Позиция и поворот из старого сохранения для неё больше не используются. Открытые двери и сетевое обновление (`fromSave == false`) не затрагиваются.
- Сборка выполнялась: `xrGame` собран в Debug и RelWithDebInfo без ошибок. Ручной чек-лист: загрузить старое сохранение с машиной на закрытых дверях (в логе есть предупреждение о деградировавшем диапазоне) — машина остаётся на месте, не подбрасывается; после загрузки двери закрыты и непроходимы; новое сохранение и загрузка обычной машины работают как раньше.

### Этап 257: удалён `character_scraper`

- Отдельная кинематическая оболочка `characters_scraper_shell` и вся её инфраструктура удалены из машины: создание и удаление шелла, регистрация в collision-группе кузова, синхронизация трансформа в `TeleportCarAndDriver`, `UpdatePhDataObjects` и `ActivateShapeIgnoringSelf`, колбэк `CollisionDetectionCallback`, проверка scraper-контактов в `WheellCollisionCallback`. Ключ `character_scraper` в конфигах машин больше не читается.
- Решение: система scraper'а удаляется целиком. Ключ `character_scraper` удалён из `veh_base.ltx` аддона (был в `[veh_base_car_definition]` и наследовался всеми машинами); в `backup*/`-копиях аддона он остался как исторический. В модах ключ игнорируется.
- Персонажи, мутанты и рейджеллы теперь взаимодействуют только с основным физическим шеллом машины (кузовом и колёсами); отдельного упрощённого упора вокруг кузова больше нет.
- Исторические упоминания scraper'а в этапах 26–250 оставлены как запись прошлых изменений.
- Сборка: `xrGame` собран в Debug и RelWithDebInfo без ошибок. Запуск не выполнялся. Ручной чек-лист: спавн машин с разными моделями и турелями не падает; персонаж и труп сталкиваются с кузовом и колёсами; взрыв и удаление машины не оставляют ошибок физики.

### Этап 258: latch дверей `no_deactivate` без гонок с шагом ODE

- `TryLatch()`/`Unlatch()`/`RemoveLatchJoint()` работают только с island оболочки двери: shell берётся из `CPHJoint::GetShell()` (добавлен геттер в `src/xrPhysics/ODE/PHJoint.h`) с запасным вариантом через leaf/car shell; fixed joint добавляется через `Island().AddJoint()` и удаляется через island, которой принадлежит joint (`joint->world` → `RemoveJoint()`), без сырых `dWorldAddJoint`/`dWorldRemoveJoint` и без флага `LatchJointInIsland`. Если island неактивен или не совпадает с миром тела, latch не создаётся: дверь остаётся в `Pending` и по таймауту уходит в legacy. `RemoveLatchJoint()` вызывается только вне ODE processing и удаляет joint через его island, не оставляя висячих записей в bookkeeping.
- Операции с joint/body из `SDoor::Update()` (вызывается из `CCar::PhDataUpdate()` внутри шага физики) больше не выполняются во время `Processing()`: они копятся в deferred-полях двери (`DeferredUnlatch/Latch/Legacy/Activate/Break/Repair/ReleaseLatch/Motor/AirResistance`) и применяются `CCar::FlushDoorPhysics()` в `UpdateCL()`/`shedule_Update()` вне шага ODE.
- У latch явное состояние `LatchMode` (`None/Pending/Fixed/Legacy`) и таймер `LatchPendingStart`. `TryLatch()` транзакционен: проверяет `CanLatch()` и позу у закрытого упора, ставит створку в закрытую позу, создаёт и привязывает fixed joint, регистрирует его в island и только после успеха деактивирует hinge; при ошибке hinge остаётся активным, лишний joint не создаётся. Успешный latch держит створку включённым телом через прямой `dBodyEnable` только если тело родителя включено (`dBodyIsEnabled(ParentBody)`), без `Disable()`/`Fix()` и без пробуждения спящей shell; `SnapLatchedPose()` удалён. `TryLatch()` также сбрасывает `DeferredAirResistance`, чтобы отложенное сопротивление не применялось к уже закреплённой створке.
- Если latch невозможен постоянно (нет родителя, родитель fixed или тела в разных ODE-мирах), дверь сразу уходит в `DeactivateLegacy()`; если тела ещё не активны/не в мире — остаётся `Pending` с закрывающим мотором и повторяет попытку до `CarDoorLatchGiveUpMs` (2.5 с). При толчке створки дальше `2*CarDoorLatchAngle` дверь возвращается в `closing` и дожимается мотором. Ежекадровый `Deactivate()` из ветки `closed` убран.
- Открытие/`Reopen`/`ClosedToOpening()` освобождают latch, активируют hinge (`EnsureHingeActive()` с отложенным `ActivateHingeNow()`) и возвращают воздушное сопротивление; при отложенной активации hinge и моторе створка будится после активации. Закрытие больше не выходит из `ClosingToClosed()` при неактивном hinge.
- `Break()`/`Repair()` вынесены в `ApplyBreakHingeNow()`/`ApplyRepairHingeNow()` с отложенными флагами `DeferredBreak`/`DeferredRepair`. `DeactivateLegacyNow()` рекурсивно снимает latch с дочерних дверей до деактивации родительского тела.
- Снятие latch перед разрывом/удалением: `UnlatchDoorLatches()` вызывается в `CCar::shedule_Update()` при фрактурном shell до `CPHSkeleton::Update()` и в `CCar::CarExplode()`/`NotificateDestroy()` до разрушения; `ReleaseDoorLatches()` в `net_Destroy()` по-прежнему снимает joint'ы без оживления hinge.
- Save/load: при спавне `LatchClosedDoors()` выполняется только без `flSavedData`. При загрузке закрытые `no_deactivate`-двери после восстановления поз и элементов финализируются `FinalizeRestoreAfterLoad()` (закрытая поза, воздушное сопротивление 0, фиксация), открытые/закрывающиеся освобождаются от latch и восстанавливают ориентацию; ранний snap створки выполняется до расчёта габаритов/проникновения, как в этапе 256.
- Box3D-бэкенд не менялся и не тестировался.
- Сборка: `xrGame` собран в Debug и RelWithDebInfo без ошибок. Запуск не выполнялся. Ручной чек-лист: дверь `no_deactivate` закрывается и держит коллизию/нагрузку без выпадения створки; открытие/повторное закрытие много раз подряд не оставляет висящих joint'ов и не ломает island; дверь, закрывающаяся на препятствие/персонажа, не фиксируется, пока створка не дойдёт до упора, и откатывается на legacy только при постоянной невозможности; попадание/толчок во время закрытия и поломка/ремонт двери не вызывают ошибок ODE; загрузка старого и нового сейва с закрытыми/открытыми дверями не подбрасывает машину и не будит спящую машину из-за одной створки; взрыв и удаление машины проходят без ошибок физики.

### Этап 259: ключ отключения дождевой защиты салона

- Добавлен необязательный ключ `[car_definition] rain_cabin_enabled` (bool, по умолчанию `true`). При `false` машина полностью отключается от дождевой защиты салона: `CCar::CollectRainShelters()` не добавляет её в список shelter'ов (ни свою, ни увиденную), поэтому не работают сухость внутренних поверхностей и отсечение травы/кустов объёмом салона, `CabinClip` для занятой машины остаётся выключенным, а `SetHudRainSheltered()` не включает `HudSheltered` в этой машине. Ключи `rain_cabin_min` / `rain_cabin_max` / `rain_cabin_center` при `false` не читаются.
- Сборка и запуск не выполнялись по правилу проекта. Ручной чек-лист: машина с `rain_cabin_enabled = false` под дождём мокнет внутри, не прореживает траву/кусты и не сушит HUD; заданные для неё `rain_cabin_*` не действуют; машина с `true` или без ключа сохраняет прежнее поведение.

### Этап 260: дублирование основных звуков двигателя из выхлопа

- Добавлен необязательный ключ `[car_sound] exhaust_sound` (bool, по умолчанию `false`). При `true` группа `SCarSound::ExhaustsSoundPosition` создаёт клоны (`ref_sound::clone`, общий сэмпл, отдельные голоса) для шести звуков двигателя: четырёх основных петель `snd_engine`, `snd_idle`, `snd_engine_decel`, `snd_engine_heavy` и one-shot `snd_engine_start`, `snd_engine_stop` — только реально заданных в `[car_sound]`. Остальные звуки двигателя/трансмиссии не дублируются.
- Копии синхронны с оригиналами: для петель копия запускается в том же вызове, что и основная петля (и только если основная реально заиграла), получает ту же частоту и громкость; для one-shot старт/стоп используется общий `PlayEngineOneShot`, который запускает копию с теми же `sm_NoOCC`-флагами, только если основной звук заиграл, выставляет split-фильтры и громкость. Копии останавливаются через `stop_deffered(CarDeferredStopFade)` вместе с оригиналами (`StopEngineVoice`), устаревшие start/stop-пары гасятся в `Start()`, `UpdateStarting()`, `UpdateStalling()` и `Drive()`, уничтожаются в `Destroy()`.
- Позиция копии — середина всех валидных костей `exhausts`: локальные позиции (`mTransform.c`) усредняются, затем переводятся в мир через `pcar->XFORM().transform_tiny`. Позиция разрешается лениво при обновлении звука и перед запуском one-shot в `Start()`/`StopSounds()`, потому что `SCarSound::Init()` вызывается до заполнения `m_exhausts` в `LoadBoneMap()`; при отсутствии валидных костей копии не запускаются, а основные звуки звучат из одной точки как раньше. Пока start/stop играют, `UpdateStarting()`/`UpdateStalling()` обновляют позиции пары через `SetEngineVoicePosition`.
- Добавлен необязательный ключ `[car_sound] exhaust_sound_cutoff` (Гц, по умолчанию `300`; неположительное/нечисловое значение заменяется на `300`, остальные зажимаются в `60–2000`). Режим разделения единственный — `split`; ключ `exhaust_sound_mode` и режим `low_only` удалены.
- Пока копия реально играет, основной голос проходит `high_pass`, копия — `low_pass` на той же частоте, обе ветви получают `Gain × 0.7071` (−3 дБ, equal-power). У фильтров фиксированные `Q = 0.7071` и крутизна `24 дБ/окт` (два биквада).
- Шейдеры добавляются только после успешного `play()`, когда у голоса есть слот, и сохраняются между запусками; повторные команды не ставятся каждый кадр. Пока копия реально не играет (нет валидных костей, копия не задана или не заиграла), основной голос не фильтруется и получает полную громкость; при остановке копии `high_pass` с основного голоса снимается. Флаги прикреплённых фильтров сбрасываются в `Destroy()`.
- Документация обновлена: `docs/engine/transport-cars-ext-spec.md` (контракт `[car_sound]`).
- Сборка и запуск не выполнялись по правилу проекта. Ручной чек-лист: разные `exhaust_sound_cutoff`; проверить холостой ход, разгон, decel/heavy, пуск и остановку двигателя (в том числе неудачный пуск), обзор с разных сторон и нахождение в салоне; копии start/stop звучат из выхлопа и не остаются после смены состояния; машина с ключом без `exhausts` или с отсутствующими костями и машина без парного звука звучат из `relative_engine_pos`/`relative_pos` без фильтра в полную громкость; `exhaust_sound = false`/без ключа — прежнее поведение без дублей.

### Этап 261: камера первого лица в осях занятого места

- Направление взгляда и пределы поворота камеры первого лица (`lim_yaw`/`lim_pitch`) теперь отсчитываются в осях занятого места, а не машины. `CCameraFirstEye` получил необязательный базовый поворот (`SetBaseRotation`/`ResetBaseRotation`), который применяется перед мировым преобразованием машины; `CCar::cam_Update` передаёт в него матрицу текущего места (`CurrentSeatTransform`: кость места плюс `driver_position`/`driver_direction` или `passenger_position_N`/`passenger_direction_N`). На боковом месте (например, `seat_right` с поворотом -90°) игрок по умолчанию смотрит вбок машины, а допустимый сектор обзора сдвигается вместе с местом; поправка `*_direction` так же наклоняет вид и сдвигает пределы.
- Для камеры турели, внешних видов и других камер первого лица базовый поворот сбрасывается/остаётся единичным; камера турели по-прежнему сама пишет направление и не меняется. Поза тела и torso сидящего актёра, а также замеры взгляда/выхода в локальных осях модели игрока автоматически становятся относительными занятого места, потому что модель актёра уже ставится матрицей места.
- Прежние точки `camera_pos_firsteye` и `camera_pos_firsteye_passenger_N` остаются координатами машины, но их смещение от исходного положения кости места поворачивается полной матрицей занятого места с учётом `*_position`/`*_direction` (при неповёрнутой кости и нулевых поправках результат прежний). `camera_pos_firsteye_seat_offset` по-прежнему задаёт смещение в осях места после поправок.
- Документация обновлена: `docs/engine/transport-cars-ext-spec.md`, `docs/docs/main/en/gameplay/general/transport.md`, `docs/docs/main/ru/gameplay/general/transport.md`.
- Проверка: Python-стенд `ixray_seat_camera_check.py` — 20/20 сценариев (поворот кости/пределы, наклон `*_direction`, состав с матрицей машины, вращение прежней позиции, `seat_offset`, сброс базового поворота). Синтаксис изменённых файлов проверен MSVC `/Zs` без ошибок. Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: боковое место PAZ (`seat_right`) — вид и пределы смотрят вбок; пассажирские места с `passenger_direction_N`; турель и внешние камеры не изменились; машина без поворота кости и поправок сохраняет прежний вид и позицию камеры.

### Этап 262: таймер торможения при burnout

- `CCar::Burnout()` выставлял общий флаг торможения `b_breaks`, но не запускал таймер `m_break_start`: он оставался нулевым. Из-за этого телеметрия приборов получала огромное `BrakeElapsed`, и `brakes_pressure` никогда не попадал в ветку нарастания давления (условие `BrakeElapsed < BrakeTime` не выполнялось). При этом `brakes_pressure_apply` реагировал, потому что насыщал `BrakeElapsed / BrakeTime` до единицы.
- Запуск таймера вынесен в `CCar::ResetBreakingTimer()`: он ставит `m_break_start` и, при индивидуальном ABS, начальное время торможения колёс. `CCar::StartBreaking()` и вход в `CCar::Burnout()` при `!b_breaks` теперь вызывают один и тот же сброс. Повторные физические шаги с зажатыми газом и тормозом таймер не перезапускают.
- Крутящий момент колёс в `Burnout()` не менялся: сброс таймера выполняется до цикла, но флаг `b_breaks` по-прежнему выставляется внутри цикла, поэтому первое неведущее колесо получает прежний момент ручника. При отпускании одной педали `UpdateBackForward()` продолжает отсчёт от того же старта, а не от нуля.
- AWD при газе и тормозе не затронут: неведущих тормозных колёс нет, `Telemetry.Brakes` остаётся ложным, приборы стоят. Обычное торможение и ручник работают как раньше.
- Проверка: Python-стенд `ixray_brake_gauge_check.py` — 16/16 сценариев (RWD/FWD burnout двигает `brakes_pressure`, `brakes_pressure_apply` плавно растёт, старый нулевой таймер воспроизводит неподвижную стрелку, AWD остаётся неподвижным, обычное торможение, отсутствие перезапуска таймера, ABS-таймеры колёс, переход burnout → торможение). Синтаксис `src/xrGame/Vehicles/Car/Car.cpp` проверен MSVC `/Zs` без ошибок. Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: RWD/FWD с приборами тормозного давления, зажать газ + тормоз — стрелка `brakes_pressure` отклоняется в первые `break_time` секунд и возвращается после; `brakes_pressure_apply` ведёт себя как раньше; AWD с газом + тормозом — стрелки неподвижны; обычное торможение с хода и ручник не изменились.

### Этап 263: подсказки входа и выхода

- Добавлены строки `car_enter` («Войти ($$ACTION_USE$$)») и `car_exit` («Выйти ($$ACTION_USE$$)»); в `CActor` за них отвечают `m_sCarEnterAction` и `m_sCarExitAction`.
- Снаружи `CActor::UpdateCL` сохраняет прежние приоритеты: багажник, `usable_bones`, дверное действие, затем вход и толчок. Rigid-дверь без физической петли (`EDoorAction::Enter`) теперь показывает `car_enter` вместо «Открыть дверь». Если дверного действия нет, но `CCar::Enter()` принимает наведение (открытый проём, сломанная дверь или машина без дверей), показывается `car_enter`; иначе у близкой машины остаётся `car_push`. Для машины без дверей `CCar::Enter()` повторяет луч-проверку ветки `Use()` (радиус кузова, попадание не дальше 1.5 м) и не трогает `m_pending_seat`.
- В первом лице изнутри `CActor::UpdateCarActionHint()` после пересадки и дверного действия (`car_character_use`/`car_door_close`) проверяет `CCar::CanExitFromInside()` и выводит `car_exit`. Проверка read-only: не вызывает `GetNearestDoor()` (скрипт багажника и рекурсивная цепь) и `Exit()` (запись `m_exit_door_bone`/`m_exit_position`). При `m_doors.empty()` выход доступен всегда; иначе ближайшая jointed-дверь под прицелом (не багажник, не рекурсивная цепь, состояние не `broken`) перехватывает использование и блокирует подсказку, даже если она `non_enterable`, а без неё возвращается результат `FindExitDoor()`. `FindExitDoor()` вынесен из `CCar::Exit()` без изменения его поведения; rigid-двери участвуют в поиске выхода как раньше.
- Строки добавлены во все 21 XML-файл с `car_character_use`: `gamedata` (8 `ui_st_screen.xml`), `gamedata_coc` (eng/rus), `gamedata_cs` (9 файлов) и `gamedata_soc` (eng/rus `string_table_level_tips.xml`), после блока `car_door_close` (в `gamedata_cs` без него — после `car_character_use`). Кодировки, CRLF, табы и отсутствие BOM сохранены; переводы: Войти/Выйти, Enter/Exit, Nastoupit/Vystoupit, Monter/Descendre, Einsteigen/Aussteigen, Salire/Scendere, Entrar/Salir, Beszáll/Kiszáll, Wsiąść/Wysiąść.
- Документация обновлена: `docs/engine/transport-cars-ext-spec.md`, `docs/docs/main/en/gameplay/general/transport.md`, `docs/docs/main/ru/gameplay/general/transport.md`.
- Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: обычная закрытая дверь снаружи — «Открыть дверь», открытая — «Закрыть дверь»; rigid-дверь — «Войти»; наведение в открытый проём, на сломанную дверь и на машину без дверей — «Войти»; вблизи без входа и дверного действия — «Толкнуть»; изнутри в первом лице пересадка и дверное действие имеют приоритет над «Выйти»; выход через открытую/rigid-дверь и из машины без дверей показывает «Выйти»; прицеливание в закрытую или `non_enterable` створку с петлёй не показывает «Выйти»; сломанная дверь, багажник и рекурсивная цепь не блокируют подсказку выхода; наведение не запускает скрипт багажника, рекурсивную цепь и не меняет точку выхода; строки отображаются во всех языках.

### Этап 264: отключение buxe, slide и breaking через существующие ключи

- Новых ключей нет. Ноль в существующих параметрах стал выключателем состояния: `wheels_spin_factor_start = 0` или `wheels_spin_factor_stop = 0` отключает `buxe` и `breaking`; `slip_sliding_threshold = 0` отключает `slide`; `vel_sliding_threshold = 0` убирает общий скоростной порог для `breaking`, `slide` и `breaking_abs`, но не отключает сами состояния.
- В `UpdateWheelTraction()` добавлены проверки `SpinSlipEnabled`, `SlideSlipEnabled` и `SpeedSlipEnabled`. Условия `buxe`/`breaking` больше не срабатывают при нулевом любом из spin-факторов, `slide` требует положительного `slip_sliding_threshold`, а скоростные проверки пропускаются только при нулевом `vel_sliding_threshold`. `breaking_abs` остаётся независимым от `breaking` и использует тот же общий скоростной порог.
- При отключении spin-состояний (`buxe`/`breaking`) и `slide` работает быстрый путь: флаги, `was_buxe`/`was_slide` и `diff_slip` сбрасываются, `friction_slip_factor`/`friction2_slip_factor` возвращаются к `1`, а `spd_dif`, переходы и сглаживание не считаются. Расчёт `breaking_abs` и `friction_nitro_factor` при этом сохраняется. В частично отключённых конфигурациях отключённое состояние не выставляет `was_*` и не выбирает свою ветку сглаживания, поэтому колесо не получает дополнительного снижения сцепления.
- `WheelSlip` теперь учитывает только включённые состояния, чтобы отключённый флаг не сдвигал `m_slip_start_time` и не влиял на `UpdateWheelieBoost()`. `m_current_slip_sliding` продолжает рассчитываться: он используется рулением и `brake_boost`; при `slip_sliding_threshold = 0` проверка порога в `brake_boost` пропускается, иначе усиление торможения отключилось бы вместе со `slide`.
- `applywheelCollisionParams()` не менялся: при множителях `1` и сброшенных флагах обычное сцепление и звук качения сохраняются, skid-эффекты не включаются. `b_burnout` при отключённом `buxe` всегда `false`, поэтому `steer_spin_boost` не срабатывает, а `steer_speed_boost` продолжает работать.
- Документация обновлена: `docs/engine/transport-cars-ext-spec.md`, `docs/docs/main/en/gameplay/general/transport.md`, `docs/docs/main/ru/gameplay/general/transport.md`, комментарии в `[m_car_base]` аддонного `configs/misc/vehicles.ltx`.
- Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: полное отключение (`wheels_spin_factor_start = 0`, `wheels_spin_factor_stop = 0`, `slip_sliding_threshold = 0`, `vel_sliding_threshold` ненулевой) — нет `buxe`/`slide`/`breaking`, колесо держит обычное сцепление, ABS работает, нитро не затронуто; только `slip_sliding_threshold = 0` — `slide` выключен, `buxe`/`breaking` и ABS работают; нулевой spin-фактор — `buxe`/`breaking` выключены, `slide` и ABS работают; `vel_sliding_threshold = 0` — состояния срабатывают без скоростного порога, включая ABS; `brake_boost` работает при нулевом `slip_sliding_threshold`; звук качения остаётся, skid-звук и следы не появляются.

### Этап 265. Поворот плеча и вынос локтя водителя от первого лица

В `configs/misc/vehicles.ltx` аддона задаются два параметра для рук на руле.

- `driver_hands_steer_twist_upperarm` задаёт долю поворота кисти, передаваемую плечу (0..1, по умолчанию 0). В Car Pack коэффициент задаётся в той же секции, что и параметры хвата.
- `driver_hands_steer_twist_upperarm_limit` ограничивает поворот в каждую сторону (0..180°, по умолчанию 75°). Ноль в любом из этих параметров возвращает прежнее управление локтями из этапа 172.

Отсчёт для каждой руки начинается с её исходного хвата. На верхней дуге плечо поворачивается вокруг линии от плечевого сустава к локтю. На нижней дуге дополнительное вращение отключено. Дуга определяется по смещению кисти от исходного хвата, поэтому при возврате руля правило остаётся тем же. При перехвате вращение включается, когда кисть проходит исходный хват в сторону верха руля. После порога `driver_hands_steer_twist_start` к ходу по ободу добавляется осевая часть доворота кисти. В зависимости от настроенной оси она может усиливать или частично компенсировать вращение. `driver_hands_steer_twist_forearm` распределяет оставшееся скручивание между предплечьем и кистью.

На верхней дуге вынос локтя пропорционален повороту плеча без дополнительного множителя. `driver_hands_elbow_out` (0..1) регулирует только нижнюю дугу. При отключённом вращении плеча он по-прежнему действует на обе дуги. `driver_hands_elbow_out_dead_zone` (0..179°, по умолчанию 45°) задаёт ход вниз от исходного хвата до начала выноса. После порога вынос плавно включается за следующие 45° или до конца полуоборота, если он ближе. В прежнем режиме нарастание линейное до 180°. При почти прямой руке вынос ограничен длиной руки. При уходе на КПП вращение плеча и вынос локтя затухают, при возврате учитывается новое положение руля.

После сборки проверить исходный хват, оба направления на 45°, 90° и до упора, перехват и быстрый возврат через центр, посадку при повёрнутом руле, поворот корпуса и переключение передач. Кисти должны удерживать точки хвата, локти не должны выворачиваться, при возврате к исходному хвату дополнительное вращение должно исчезнуть. Сравнить с отключённым вращением и отдельно с `driver_hands_elbow_out = 0`.

### Этап 266: точная проверка высоты потолка при вставании

- Проверка вставания в `CPHMovementDynamicActivate.cpp` (этап 17) пускала луч вверх из центра целевого бокса на длину `boxes[id].getradius()` — полного 3D-радиуса бокса. У бокса стоящего актёра полуразмеры `(0.35, 0.925, 0.35)`, поэтому радиус `~1.05 м` от центра на высоте `0.9 м` проверял потолок до `~1.95 м`, хотя верх бокса находится на `1.825 м`. Из-за горизонтальных полуразмеров проверка требовала лишние `~12 см` высоты и не давала встать в машинах, где крыша выше стоячего бокса, но ниже этой завышенной границы (например, в просторном кузове RAF/PAZ).
- Теперь длина луча и порог попадания равны полуразмеру целевого бокса по Y (`BoxHalfExtents.y`) — расстоянию от центра целевого бокса до его верха (`0.925 м` для стоячего бокса, `0.775 м` для промежуточного). Для боксов `0` и `1` по-прежнему проверяется только верхняя грань целевого бокса; радиус бокса остался только для построения фрустума поиска ближайших физических объектов. Бокс, который помещается под крышу, больше не отклоняется из-за выступающих вперёд/назад/в стороны полуразмеров.
- Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: внутри просторного кузова (RAF/PAZ, где до крыши больше высоты стоячего бокса, но меньше старого завышенного порога) после приседа игрок встаёт в полный рост; внутри низкой кабины, где крыша ниже верха стоячего бокса, вставание по-прежнему блокируется; при вставании под низким перекрытием/в узкой кабине крыша не толкается и машина не переворачивается.

### Этап 267: инерционное затухание громкости whine

- Раньше при `vol_start <= 0` вызов `CCar::SCarSound::Whine()` сразу обнулял громкость (`Sound.set_volume(0.f)`) и вызывал `stop_deffered(CarDeferredStopFade)`. Из-за нулевой громкости отложенный стоп не давал слышимого затухания: звук обрывался.
- Добавлено поле `CCar::m_whine_volume_scale`, в которое активная ветка записывает текущий `vol`. Когда whine нужно выключить, громкость уменьшается экспоненциально с той же инерцией `2.5`, что и `m_whine_sound_scale`: `m_whine_volume_scale *= (1 - 2.5 * Dt)`, `Dt` ограничен 0..0.1 с.
- Пока фактическая громкость `m_whine_volume_scale * volume` выше `0.1`, звук продолжает играть, а частота продолжает пересчитываться по той же инерции, что и `m_whine_sound_scale` (поэтому при резкой блокировке колёс тон не застывает). Как только громкость достигает `0.1` или ниже, она обнуляется и вызывается прежний `Sound.stop_deffered(CarDeferredStopFade)`; повторные кадры не перезапускают стоп, пока `m_whine_volume_scale <= 0`.
- В ветках раннего выхода (`m_driving_wheels.empty() || Speed <= EPS`, нефинитный `avg_speed`) `m_whine_volume_scale` сбрасывается в 0 вместе с остановкой звука.
- Документация обновлена: `docs/engine/transport-cars-ext-progress.md` (этап 267).
- Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: разогнаться и замедлиться ниже порога whine — звук плавно уходит в 0 за счёт инерции, не обрываясь и не щёлкая; после остановки и повторного разгона whine снова появляется.

### Этап 268: настраиваемое затухание whine по передачам

- Параметр `[car_sound] whine_volume_decrease` стал числом `0..1` (по умолчанию `0.75`) вместо булева флага. `0` отключает уменьшение громкости по передачам, `1` оставляет её неизменной.
- Для `whine_sound` (если не используется отдельный `whine_reverse_sound`) громкость на передаче `Gear` умножается на `powf(whine_volume_decrease, Gear - 1)`: при `0.75` это `1.0`, `0.75`, `0.5625`, `0.421875` для 1–4 передач. Задний ход при общем `whine_sound` по-прежнему считается первой передачей (`Gear = 1`), отдельный `whine_reverse_sound` множитель не получает.
- Значение читается как число `float` и ограничивается диапазоном `0..1`; нечисловые значения сбрасываются на `0.75`.
- Документация обновлена: `docs/engine/transport-cars-ext-progress.md` (этап 268).
- Сборка и запуск игры не выполнялись по правилу проекта. Ручной чек-лист: `whine_volume_decrease = 0.75` — на 2-й передаче громкость 3/4 от первой, на 3-й — 9/16; `whine_volume_decrease = 0` — громкость одинакова на всех передачах.

### Этап 269: точки источников звука и партиклов машин в Level Inspector

- На вкладке **Objects Space** добавлен слой **Car emitter points**, подчинённый галке **Render → Objects** (флаг `ESF_DRAW_CAR_EMITTER_POINTS`). Слой рисует маленькие сферы с подписями: голубые — позиции звуков, оранжевые — места выхода партиклов.
- Позиции собирает `CCar::CollectEmitterPoints`: `sound position` по `relative_pos`, `engine sound position` по `relative_engine_pos`, `exhaust sound position` в середине выхлопных костей при активной группе `ExhaustsSoundPosition` (`[car_sound] exhaust_sound = true`). Партиклы: `exhaust N` по костям `exhausts` из `[car_definition]` и `particles N` / `particles N.M` по группам `particle_bones1`, `particle_bones2`, `particle_bones3` из `[damage_particles]`; позиция групп считается через `TParticlesPlayer::GetBonePos` с учётом `[particle_bones]`.
- Документация обновлена: `docs/engine/level-inspector.md`, `docs/docs/main/ru/utilities/level-inspector.md`, `docs/engine/transport-cars-ext-progress.md` (этап 269).
- Сборка и запуск игры не выполнялись по правилу проекта. Выполнены только синтаксические проверки MSVC `/Zs` для `Car.cpp` и `LevelInspector.cpp`. Ручной чек-лист: включить **Car emitter points** и сверить голубые метки с `relative_pos`, `relative_engine_pos` и активной позицией выхлопного звука, а оранжевые — с концами выхлопных труб и местами выхода частиц повреждений с учётом смещений `[particle_bones]`; снять **Objects** — все три слоя и их чекбоксы должны отключиться.

### Этап 270: отключение блокировки дифференциала через diff_lock_power = 0

- Удалён отдельный ключ `[car_definition] diff_lock` и поле `CCar::b_diff_lock`: он больше не читается из конфигурации. Вместо него блокировку включает только `diff_lock_power > 0`; `0` (и отрицательные значения) полностью отключает перераспределение момента и страховочную нормировку в `Parabola()`.
- Значение `diff_lock_power` по умолчанию изменено с `1.0` на `0.0`, поэтому без явной настройки блокировка дифференциала выключена. При положительном значении формула, `diff_lock_power_min` и `diff_lock_speed` работают как раньше; при `diff_lock_power = 0` цели колёс остаются `1`, а коэффициенты плавно возвращаются к `1`, если значение изменили на ходу.
- Старый ключ `diff_lock` в конфигурациях машин можно удалить: он игнорируется. Чтобы включить блокировку, нужно задать `diff_lock_power` больше нуля (например, `1.0` — прежнее поведение для `diff_lock = true` и `diff_lock_power = 1.0`).
- Документация обновлена: `docs/engine/transport-cars-ext-progress.md` (этап 270).
- Сборка и запуск игры не выполнялись по правилу проекта. Выполнена синтаксическая проверка MSVC `/Zs` для `Car.cpp`, `CarEngine.cpp` и `CarWheels.cpp`. Ручной чек-лист: без `diff_lock_power` (или при `0`) на машине с одним поднятым/пробуксовывающим ведущим колесом момента на здоровых колёсах не прибавляется; при `diff_lock_power = 1.0` прежнее перераспределение возвращается; после смены значения с положительного на `0` коэффициенты плавно возвращаются к `1`.

### Этап 271: скрытие совпадающей метки engine sound position

- `CCar::SCarSound` запоминает, был ли `[car_sound] relative_engine_pos` задан явно (`RelativeEnginePositionSet`). Если ключа нет, позиция двигателя по-прежнему берётся из `relative_pos` (включая значение по умолчанию), но `CCar::CollectEmitterPoints` не добавляет вторую голубую метку `engine sound position`, чтобы её текст не накладывался на `sound position`.
- При явно заданном `relative_engine_pos` отображаются обе метки; fallback без ключей больше не пытается повторно читать отсутствующую строку `relative_pos`, а копирует уже загруженное значение.
- Документация обновлена: `docs/engine/level-inspector.md`, `docs/docs/main/ru/utilities/level-inspector.md`, `docs/engine/transport-cars-ext-progress.md` (этап 271).
- Сборка и запуск игры не выполнялись по правилу проекта. Выполнена синтаксическая проверка MSVC `/Zs` для `Car.cpp` и `CarSound.cpp`. Ручной чек-лист: машина без `relative_engine_pos` — видна одна метка `sound position`; с явным `relative_engine_pos` — видны обе метки в своих позициях.

### Этап 272. Двери и выход из салона от первого лица

- `CCar::FindInsideDoor` выбирает ближайшее попадание в видимую геометрию или доступную для луча коллизию подвижной двери, включая дочерние кости. Кузов и оборудование салона больше не перекрывают створку. Положение петли за камерой само по себе не исключает дверь из поиска.
- Подсказка и кнопка использования проверяют одну и ту же цель. Пересадка сохраняет приоритет. Попадание в открытую створку или её коллизию позволяет закрыть дверь, в том числе через щель у наклонной рамки `veh_uaz_van`.
- Для выхода `SDoor::RayHitsClosedDoor` переносит луч из системы координат закрытой двери в текущую позу створки и проверяет её треугольники. Габариты служат для быстрого отсева. Попадания только в прежнюю коллизию недостаточно. Пустое окно без полигонов само по себе не даёт выйти.
- Для неподвижных дверей и створок без данных о вершинах сохранена прежняя проверка. Взаимодействие снаружи, выход от третьего лица и расчёт позиции персонажа не менялись.
- На геометрии OGF отдельно проверены направления лучей для `veh_brdm_nogun` и `veh_uaz_van` при разных углах открытия. Сборку и игру не запускали. В игре проверить закрытие `left_door` через `kabina` на БРДМ, закрытие через щель у петли на УАЗе и выход через свободную часть проёма. Повторить после загрузки сохранения с открытой дверью.

### Этап 273. Удержание руля на максимальном угле

- Каждое рулевое колесо запоминает направление при достижении упора. Пока водитель удерживает ту же команду, небольшое отклонение угла на очередном шаге физики больше не включает рулевой мотор повторно. Оба ограничения остаются на выбранном упоре, заданная скорость мотора равна нулю.
- Отпускание руля, смена направления и повторная инициализация колеса снимают прежнюю фиксацию. Углы модели, порог входа в упор, скорость руления, инверсия и возврат в центр сохранены.
- В игре проверить на 50 и 100 Гц длительный поворот в обе стороны на ходу, отпускание клавиши, перекладку руля и возврат к центру. В `rs_car_info` при удержании упора значения `steering_limit_lo` и `steering_limit_hi` должны оставаться равными, а `steering_velocity_max` — нулевым. Сборку и игру не запускали.

### Этап 274. Прерывание запуска двигателя и звук стартера

- Прерывание запуска во время прокрутки стартера обрабатывается через `StopEngine()`: отмена срабатывает и при `b_starting`, даже если двигатель ещё не завёлся (`b_engine_on == false`, в том числе при пустом баке или неудачной попытке).
- Клавиша запуска/остановки (`SwitchEngine`) и восстановление состояния машины (`RestoreEngineAndLights`) останавливают как работающий двигатель, так и активную прокрутку стартера.
- `SCarSound::StopStarterVoice()` централизованно останавливает основной звук стартера `engine_start` и его копию из выпускных костей (`exhaust_sound`) через `stop_deffered`. Он вызывается при переходе в остановку/заглушку, сбросе звука и в `Drive()`, поэтому стартер не остаётся играть поверх звука остановки или запущенного двигателя.
- `UpdateStarting()` при отмене (`b_starting == false` до истечения `engine_sound_start_dellay`) сразу переводит звук в остановку и убирает выхлопы, не дожидаясь таймера неудачной попытки. Штатная неудачная попытка по-прежнему ждёт `engine_sound_start_dellay`.
- `UpdateStalling()` больше не вызывает остановку стартера каждый кадр: повторный `stop_deffered` во время затухания сбрасывал бы таймер затухания.
- Обнуление здоровья (`Hit`/`SetfHealth`/`StartExplosionTimer`), сторож стартера и асинхронная остановка выхлопов учитывают `b_starting`: отмена запуска при нулевом здоровье глушит стартер и выхлопы, а запоздавший `ascExhoustStop` не гасит выхлопы немедленно начатого нового запуска.
- Нормальный успешный запуск, штатная неудачная попытка и остановка уже работающего двигателя сохранены.
- Сборку и игру не запускали. В игре проверить: прервать запуск клавишей двигателя на середине прокрутки (с топливом и с пустым баком) — звук стартера и его копия из выпускных труб стихают сразу, без остаточного наложения; отменить запуск скриптом (`StopEngine`); нанести урон до нуля здоровья и вызвать `Stall` во время запуска; сразу же повторить запуск после отмены (новые выхлопы должны играть); обычные запуск, неудачный запуск по таймеру и остановка с `exhaust_sound=true` и `exhaust_sound=false`.

### Этап 275. Окружная скорость шины при расчёте сцепления

- Для `buxe`, `breaking`, ABS и `diff_slip` скорость шины вычисляется по модулю угловой скорости колеса и текущему радиусу его коллизии. В ODE тот же расчёт используется для `friction2_lock_factor` и учитывает уменьшение коллизии при поломке и восстановление после ремонта.
- Движок игнорирует `radius_factor` в `[wheels_params]` и секциях отдельных колёс. Привод использует отношение исходного радиуса коллизии к `reference_radius`. Для настройки целевой скорости вращения и тяги отдельного колеса остаются `velocity_factor` и `torque_factor`.
- Следы, проба воды, брызги и звуки шин учитывают фактический радиус коллизии. При поломке ODE применяет `broken_radius_factor` к исходному размеру, при ремонте восстанавливает его. В Box3D коллизия сохраняет исходный размер.
- В игре проверить прямолинейный накат, пробуксовку под газом, торможение с ABS, поломку и ремонт колеса, а также загрузку сохранения с повреждённым колесом. При свободном качении на прямой не должно быть ложных срабатываний `buxe` и `breaking`.

### Этап 276. Автоматический опорный радиус и тяга колёс разного размера

- Если в `[car_definition]` ключ `reference_radius` отсутствует или равен нулю, при инициализации берётся среднее арифметическое исходных радиусов колёс из `driving_wheels`. Повреждение и ремонт не меняют это значение. При отсутствии пригодных радиусов используется 1 м.
- Положительное значение, в том числе унаследованное из базовой секции, сохраняется. Чтобы включить автоматический расчёт при наследовании, задайте `reference_radius = 0` в секции машины.
- Привод умножает момент на отношение исходного радиуса колеса к опорному, а целевую угловую скорость делит на то же отношение. При одинаковых коэффициентах привода, равных долях дифференциала и исправных колёсах расчётная сила тяги и целевая окружная скорость одинаковы. Если радиус колеса отличается от опорного, тяга изменится и у машин с явно заданным `reference_radius`.
- Для проверки с четырьмя ведущими колёсами радиусом 0,6 м и четырьмя радиусом 0,4 м автоматический опорный радиус должен составить 0,5 м. Множители момента равны 1,2 и 0,8 соответственно. Проверить также одиночную ведущую ось, задний ход, поломку и ремонт колеса.

### Этап 277. Независимая калибровка тормозов

- Обычный тормоз и ручник используют среднее арифметическое исходных радиусов колёс из `breaking_wheels`. Моменты `break_torque` и `hand_break_torque` каждого колеса умножаются на отношение его исходного радиуса к этому среднему. При одинаковых колёсах множитель равен единице.
- Изменение `reference_radius`, состава ведущих колёс или состояния шин не меняет калибровку тормозов. Для обоих тормозов используется весь список `breaking_wheels`, включая колёса с нулевым моментом ручника.
- Для проверки с тормозящими колёсами радиусом 0,4 и 0,6 м множители должны составить 0,8 и 1,2. При одинаковом нажатии и без вмешательства ABS сравнить тормозные моменты с разными `reference_radius`, отдельно для педали и ручника.

### Этап 278. Удержание открытых пружинных дверей

- При `spring_loaded = true` предельный момент удержания открытой двери равен моменту открытия, как раньше при `hold_torque_factor = 1`. Значение `hold_torque_factor` из секции `[doors]` или секции кости теперь влияет только на обычные двери.
- Скорость открытия, возврат пружины, демпфирование и угол упора сохранены. Для проверки на `veh_brdm_nogun` при 50 Гц открыть передние створки, проверить отсутствие дрожания и переход машины в сон при `hold_torque_factor = 0.04` и `1`. Повторить после загрузки сохранения с открытыми створками. На уклоне проверить, что обычная дверь по-прежнему реагирует на настройку.

### Этап 279. Независимые ограничения дверей

- Ключи `non_enterable` и `non_exitable` удалены. В секции `[doors]` и отдельно для каждой кости действуют `no_entry_exit` для прохода, `no_open_inside` для управления из салона и `no_open_outside` для управления снаружи. Все три по умолчанию выключены. Запрет управления распространяется на открытие и закрытие всей связанной цепочки.
- Подсказка входа и посадка проверяют проём. Ближний запрещённый проём проверяется по геометрии закрытой створки, если она доступна. При выходе в третьем лице машина пропускает двери, которые нельзя открыть из салона и которые для выхода пришлось бы открывать.
- Проверить передние створки БРДМ и БТР из салона и снаружи, включая попытку сесть через открытый проём. Проверить капот снаружи, рамку стекла с обеих сторон, штатные боковые двери и автоматический выход из третьего лица.

### Этап 280. Сопротивление движению дверей

- Для дверей с физической петлёй `linear_factor` и `angular_factor` наследуются из `[doors]` независимо. В секции кости можно заменить любой из них, в том числе нулём. Если ключ нигде не задан, для него сохраняется нулевое сопротивление.
- При создании машины общая настройка костей больше не возвращает сопротивление уже закрытой створке. Открытие и загрузка открытой двери восстанавливают оба рассчитанных значения. Для остальных костей правила прежние.
- Для проверки задать оба множителя в `[doors]`, у одной двери обнулить только `linear_factor`, у другой изменить только `angular_factor`. Сравнить поведение при открытии, после повторного закрытия и открытия, а также после загрузки сохранения с открытыми дверями.

### Этап 281. Независимые настройки сопротивления машины и костей

- В `[air_resistance]` отсутствующий `linear_factor` или `angular_factor` принимается равным `1`. Можно задать только `downforce`.
- На отдельных физических костях каждый множитель сопротивления меняет только свою составляющую. Вторая сохраняет текущее значение элемента. Для створок с петлёй действуют правила этапа 280.
- Параметры `linear_limit` и `angular_limit` применяются только вместе. То же правило действует для `linear_scale` и `angular_scale`. Для проверки задать колесу только `linear_limit` и убедиться, что оба лимита остались прежними, затем задать оба параметра.

### Этап 282. Снижение нагрузки от машин

Новых параметров машины нет. Частота физики, порядок приложения сил по колёсам и пороги сцепления сохранены.

- На уровнях с постоянной статической геометрией для каждого колеса проверяется объём вокруг вертикального луча. Пока весь луч остаётся внутри проверенного сухого объёма, отдельный запрос не нужен. Рядом с водой повторно используется только полностью совпадающий луч. При движении в воде, смене геометрии и потоковой загрузке учитывается актуальная поверхность. Сопротивление, брызги и воздействие опасной воды на водителя обрабатываются на физическом шаге.
- Общие параметры колёс рассчитываются один раз за шаг. Моменты возвратных костей суммируются по заранее подготовленным индексам. ODE пропускает повторную запись одинаковых параметров подвески. В Box3D установка этих параметров также обновляет мотор и пробуждает тела, поэтому вызов сохранён.
- Укрытия от дождя отбираются каждый кадр с приоритетом своей машины и лимитом восемь. Кабина от первого лица продолжает скрывать растительность в сухую погоду. Проверка выхлопа учитывает смену повреждённого варианта в том же кадре. R4 ищет эффекты по отдельному индексу имён.
- Для сравнения в профилировщике использовать одинаковые маршруты и количество активных машин. В трассировке CPU сравнить Car.Wheels, Car.DynamicSuspension, Physics.Hinge2SuspensionChange, Car.WaterDrag (AreaQueries и WaterRays вместе), Car.ReturnBones, Car.Exhausts, Car.RainShelters и Car.ParticleEffectExists. Сравнить среднее время и пики на стоянке, при разгоне и торможении, на восьмиколёсной машине и в группе машин.
- После сборки проверить узкую полосу воды, мост, смену глубины и выход на сушу, неподвижную машину с водителем в опасной воде, пробуксовку, телепортацию и загрузку сохранения. Сопоставить со старой версией осадку подвески, засыпание кузова, ABS, занос и возврат костей. Проверить перезапуск двигателя, повреждение выхлопа, смену камеры и удаление машин при наличии более восьми видимых кабин.

### Этап 283. Ориентированные следы колёс без разрывов на скорости

- Причина разрывов: след ставился квадратной меткой один раз за шаг физики (ODE 100 Гц, Box3D 150 Гц). На 60 км/ч шаг проходит около 0.17 м, а сторона квадрата равна `2 * tire_trail_wallmark_size` (0.2–0.4 м), причём видимая часть текстуры занимает только около 70–75% квадрата. Соседние метки не перекрывались. `tire_trail_similars` только отбрасывает или заменяет похожие метки и на разрывы не влияет.
- Для последовательных шагов одной колеи ставится одна вытянутая метка вдоль отрезка между предыдущей и текущей точками наземного зонда. Ширина остаётся `2 * tire_trail_wallmark_size`, длина равна `2 * tire_trail_wallmark_size + длина отрезка`, центр совпадает с серединой шага, а ось текстуры V направлена вдоль движения в плоскости треугольника. Соседние метки перекрываются на `2 * tire_trail_wallmark_size`.
- Метка ставится по накопленному времени: один раз за 0,02 с симуляции (50 Гц). На 150 Гц используется каждый третий шаг физики, поэтому шаг между метками, их длина и растянутый вид не зависят от `ph_frequency`; на 50 Гц метка по-прежнему ставится каждый шаг.
- На первом контакте ставится квадратная метка с направлением колеса. При продолжении след ориентируется вдоль перемещения в плоскости треугольника. Смена материала, перемещение более чем на 4 м, отключение следов, отсутствие текстуры или запрет меток на поверхности прерывают полосу.
- Если за шаг физики ни одно колесо не коснулось твёрдой поверхности уровня, все полосы обрываются сразу. После приземления следы начинаются заново. Когда у машины есть опора, пропуск сигнала скольжения или контакта отдельного колеса допускается до 0,02 с подряд. На каждом таком шаге луч должен подтвердить ту же поверхность на расстоянии от центра колеса не больше радиуса плюс 5 мм. Во время пропуска метки не ставятся.
- В R4 обход треугольников для шин начинается с места попадания луча колеса. Если исходный треугольник уже выгружен, метка пропускается. Для пуль, крови и ножей сохранён прежний выбор начального треугольника. Повторные контакты колеса за один шаг не добавляют меток. Настройки `tire_trails`, `tire_trail_wallmark_size`, `tire_trail_similars` и отбор похожих меток сохранены.
- После сборки проверить торможение и занос на 60, 120 и 200 км/ч при 50 и 150 Гц, стыки треугольников, повороты и склоны. На трамплине проверить короткий и длинный отрыв всех колёс, на бордюре — отрыв одного колеса. Проверить смену материала, телепорт и прежний вид следов пуль, крови и ножей.

### Этап 284. Колёса спящих машин

На ODE пустая машина с заглушённым двигателем после засыпания пропускает повторные расчёты геометрии осей, подвески, прижимной силы, звука шин и сцепления. Сначала должны завершиться таймеры контактов и восстановление сцепления, а параметры пружин и демпферов должны перестать меняться. Шины продолжают остывать, дождь влияет на сцепление при первом контакте. Сохраняются обработка дверей, буксировки, двигателя, рулевого управления, воды и возвратных костей. Настройки рулевых ограничителей и алгоритм засыпания остались прежними. Box3D продолжает использовать полный расчёт.

- В записи CPU сравнить `Car.Wheels` и `Car.SleepingWheels`. В `Car.Counters` поле `physicsUpdates` включает оба варианта, `sleepingWheelUpdates` считает только облегчённые обновления по машинам и шагам.
- После сборки проверить сон при 50 и 150 Гц, пробуждение выстрелом, толчком и посадкой, открывание двери, повторное засыпание, смену частоты и дождя на стоянке. На первом шаге после пробуждения проверить сцепление, подвеску и рулевое управление. Сравнить нагрузки при одинаковом количестве активных машин.

### Этап 285. Удержание рулевых колёс в центре

При отпущенном руле каждое колесо фиксируется, когда угол по модулю меньше 0,0002 рад или колесо пересекает центр между двумя шагами возврата. После этого оба предела остаются нулевыми, а шарнир сам исправляет отклонение без повторного запуска мотора возврата. Команда влево или вправо немедленно снимает фиксацию и сбрасывает направление предыдущего возврата. Скорость руления и крайние положения сохранены.

После сборки проверить на 50 и 150 Гц пределы Hi и Lo у неподвижной машины, засыпание после толчка, короткие нажатия в обе стороны из центра, смену направления без паузы и отпускание руля после полного поворота. Повторить с нелинейным и инвертированным рулением.

### Этап 286. Ввод руления и замеры на полигоне

В car info строка STEER STATE показывает направление Idle, Left или Right, принятые флаги L и R и состояние физики. У рулевых колёс WHEEL STATE дополнительно показывает удержание центра, возврат, поворот или крайнее положение. При удержании кнопки поворота машина сверяет направление с клавиатурой, поэтому пропущенное нажатие или отпускание противоположной кнопки можно восстановить без повторного нажатия. При одновременном удержании двух кнопок руль возвращается в центр. Стик может сразу сменить направление без промежуточного нуля.

В записи CPU метка Car.SteeringInputRecovered означает исправление расхождения при удержании. Car.Steering показывает принятое направление и параметры первого рулевого шарнира на физическом шаге машины с водителем. На 50 и 150 Гц проверить старт поворота из сна, быстрое чередование направлений, удержание двух клавиш с последующим отпусканием одной, смену места и управление турелью.

Ручник на пустой стоящей машине допускает облегчённое обновление колёс с сохранением итогового момента мотора. Под дождём список кабин защищён отдельно от расчёта капель. Повторить этапы idle, away, back, shooting, settle, rain. Проверить sleepingWheelUpdates на стоянке, время Car.RainShelters и Lock wait в дождь, сухость кабины и удаление машин из зоны видимости.

### Этап 287. Попадания и восстановление выхлопа

- Удалена неиспользуемая перегрузка обработки удара с небезопасным обращением к кости. Для корректных попаданий сохранены расчёт урона и физический импульс. Индекс за пределами скелета обрабатывается как попадание без выбранной кости. Общий урон сохраняется, а урон отдельным колёсам и дверям не начисляется. Дополнительные звуки, частицы и поправка импульса по вертикали не включались.
- После загрузки остановка двигателя отменяет восстановление выхлопа. Если у исправной машины нет обычного эффекта, после ремонта прекращается повреждённый выхлоп. Запуск стартером сохраняет прежнюю логику.
- После сборки проверить попадания по кузову, колёсам и дверям, загрузку с работающим двигателем, немедленную остановку, повторный запуск и ремонт машины с одним повреждённым вариантом выхлопа.

### Этап 288. Плавный набор громкости холостого хода при запуске

- После реального запуска двигателя `snd_idle` больше не начинает играть сразу с полной громкостью: его целевая громкость умножается на линейный множитель, который на первом кадре звучания равен `0`, а через `0.5` с — `1`. Частота, позиция и правило разделения громкости с копией выхлопа при `exhaust_sound = true` не менялись; копия получает тот же множитель через общую установку громкости.
- Набор начинается только после истечения `engine_sound_start_dellay`, когда `snd_idle` фактически запущен. Восстановление уже работающего двигателя из сохранения или сетевого состояния (`Drive()` без `Start()`) идёт без плавного набора. Отмена или неудачный запуск, остановка, заглушение, повторный `Init()`, `SwitchOff()` и `Destroy()` сбрасывают состояние. Повторный успешный запуск после остановки снова начинает набор с нуля.
- Для отсчёта используется разница `Device.dwTimeGlobal`; беззнаковая разница переносит переполнение счётчика, а скачок времени насыщает множитель на `0..1`, не давая `NaN` или выход за пределы. При достижении `0.5` с множитель равен ровно `1` и дальнейшие кадры его не пересчитывают.
- Проверка: сборка и запуск игры не выполнялись. После сборки проверить на машине с `idle_sound`: первый кадр после `engine_sound_start_dellay` — тишина по `snd_idle`; монотонный рост громкости; ровно через `0.5` с громкость равна цели при отпущенном газе; с `exhaust_sound = true` обе копии нарастают синхронно; неудачный запуск без топлива, отмена старта, остановка и повторный запуск; загрузка сейва с работающим двигателем сразу даёт целевую громкость; скачок времени/переполнение счётчика не ломает звук.

### Этап 289. Инверсия разделения частот выхлопа

- Отрицательное значение `exhaust_sound_cutoff` включает обратное распределение частот: основной голос получает `low_pass`, копия выхлопа — `high_pass`; частота среза равна модулю значения. Например, `-800` — инверсия на `800 Гц`. Положительное значение сохраняет прежнее поведение (`high_pass` у основного голоса, `low_pass` у копии), `0` и нечисловые значения дают `300 Гц` без инверсии. Модуль, включая отрицательные значения, зажимается в `60–2000 Гц`.
- Состояние фильтров каждого голоса хранит прикреплённые `high_pass` и `low_pass` раздельно; при активной копии включается нужная пара, лишний фильтр снимается, а при отсутствии копии оба фильтра с основного голоса снимаются. Разделение громкости `0.7071` и остальная логика `exhaust_sound` не менялись.
- Проверка: сборка и запуск игры не выполнялись. После сборки проверить на машине с `exhaust_sound = true`: `exhaust_sound_cutoff = 300` и `800` (прежнее распределение), `-300` и `-800` (инверсия), граничные `-10`/`-5000` (зажим `60`/`2000` с инверсией), `0` и текстовое значение (сброс на `300` без инверсии), а также запуск, остановку, повторный запуск и сохранение/загрузку с работающим двигателем.

### Этап 290. Перечитывание `[particle_bones]` при `rs_car_reload`

- Причина: `CEntity::net_Spawn` загружает `[particle_bones]` в компонент частиц до того, как `CCar::net_Spawn` вызывает `ReloadUserData()`. До перезагрузки инстанс делит user data с базовой моделью из пула, поэтому компонент сохранял старые кости и смещения, и метки `particles N`/`particles N.M`, а также реальный запуск частиц после пересоздания машины продолжали использовать прежний модельный ltx.
- Теперь после `ReloadUserData()` машина повторно загружает список костей частиц из свежего user data экземпляра. Повторная загрузка сбрасывает маску костей при каждом вызове, а не только при наличии секции `[particle_bones]`: удалённые кости не остаются в поиске ближайшей зарегистрированной кости, а при отсутствии секции используется корень скелета по умолчанию.
- Проверка: сборка и запуск игры не выполнялись. После сборки изменить `[particle_bones]` в модельном ltx (добавить или убрать кость, изменить смещение) и выполнить `rs_car_reload`: оранжевые метки `particles N`/`particles N.M` в Car emitter points и запуск частиц повреждений/колёс должны сразу использовать новые кости и смещения. Затем убрать секцию `[particle_bones]` — метки должны вернуться к корневой кости. Повторить reload несколько раз, обычный спавн машины и загрузку сохранения.

### Этап 291. Профили моделей рук водителя

- `CCarDriverHands` получил типизированный профиль модели рук `[driver_hands_profile_<id>]` в `pSettings`. Профиль применяется поверх `driver_hands_*` машины после загрузки visual и bind-позы: `scale_factor` умножает `driver_hands_scale`, `position_offset` прибавляется в осях сиденья, `rotation_offset` композируется с `driver_hands_rotation`, `left/right_hand_rotation_add` композируются в общей системе кисти до зеркального пересчёта правой руки, `finger_angle_mul/add` правят углы сгиба пальцев, оси пальцев и большого пальца могут переопределяться локальными векторами. Модельные векторы локтей и `driver_hands_gear_path` масштабируются отдельно (`elbow_mul`, `gear_elbow_mul`, `gear_path_mul`), ширина плеч и `driver_hands_stretch` могут переопределяться. Физические точки машины/мира (`left_grip`, `right_grip`, `gear_offset`, `regrip_lift`, `regrip_over_radial`) профиль не трогает.
- Добавлены `left_hand_position_add` и `right_hand_position_add` — смещение цели IK кисти в метрах в локальной системе кисти при целевой ориентации. Оно применяется к итоговой цели в `SolveArms` после смешивания руля и рычага и делится на итоговый масштаб модели, поэтому задаётся в физических метрах и действует одинаково на руле, в перехвате и на рычаге. Это компенсация разной геометрии кисти относительно кости: у NewHands основания пальцев (`bip01_*_finger1..4`) после масштаба лежат примерно на 1,9 см дальше от запястья, чем у штатной модели `wpn_hand_01`, а bind-ориентации кистей различаются (около 139° слева и 160° справа). Для NewHands пальцы направлены по локальной оси `+X`, поэтому стартовое смещение `-0.019, 0.002, 0` для обеих кистей отодвигает запястье назад относительно пальцев; малые `Y/Z` подбираются по посадке конкретной машины.
- Профиль выбирается в `Load` после чтения bind-позы и до `ReadConfig`/`SetupFingers`: явный ключ машины `driver_hands_profile = auto|none|<id>`, затем совпадение подписи bind-скелета (`skeleton`), затем аддон-владелец OGF (`addon` через `FS.exist` и `GAddonsManager->FindAddon`). Подпись скелета (FNV-1a по именам костей и bind-матрицам с округлением) и имя аддона логируются при каждой загрузке; неоднозначность и неизвестный явный id пишутся предупреждением. `Destroy()` сбрасывает профиль, чтобы смена аутфита или перезагрузка не оставляла старую модель.
- Готовая секция `[driver_hands_profile_gunslinger_newhands]` (`addon = GunslingerModHands`, `scale_factor = 0.65`, `position_offset = 0, 0.19, 0.07`, `left/right_hand_rotation_add = 80, 20, -60`, `left/right_hand_position_add = -0.019, 0.002, 0`, `elbow_mul = 1.365`, `gear_path_mul = 1.365`) добавлена в основной аддон карпака `configs/misc/vehicles.ltx` рядом с блоком `driver_hands_*`; в `[m_car_base]` добавлен закомментированный ключ `driver_hands_profile = auto`.
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину со штатными `wpn_hand` (в логе `no profile matched`, поза не изменилась) и с Gunslinger NewHands (в логе выбран профиль по `addon = GunslingerModHands`, руки соразмерны штатным, кисти на руле и рычаге не вывернуты и ладонь/пальцы стоят на ободе и рычаге как у штатной модели); проверить смену аутфита с одних рук на другие, `driver_hands_profile = none`, явный `<id>`, несуществующий `<id>` и наследование секции профиля.

### Этап 292. Приоритеты выбора профиля рук, селектор `visual` и проверка секций

- Автоподбор `driver_hands_profile = auto` переделан: профиль участвует, если совпал хотя бы один указанный в нём селектор. Профиль с совпадением всех указанных селекторов выше любого частичного совпадения; внутри группы больше совпавших селекторов важнее меньшего, затем `skeleton` важнее `visual`, а `visual` важнее `addon`. При равном лучшем ранге берётся лексикографически первая секция (`pSettings` хранит секции в таком порядке), а в лог пишутся предупреждение и остальные кандидаты. Профиль без действительных селекторов в авторежиме не участвует и доступен только явным выбором.
- Добавлен селектор `visual`: путь загруженной модели рук относительно `meshes`, сравниваемый без учёта регистра, направления слэшей (`/` и `\`, повторные разделители схлопываются) и расширения `.ogf`. В лог при каждой загрузке рук теперь выводятся подпись skeleton, addon, нормализованный visual и совпавшие селекторы (`by skeleton+visual`, `by addon` и т.п.); частичное совпадение помечается `, partial`, неоднозначность пишется предупреждением, а отсутствие совпадений — строкой `no profile matched` (`!`, если секции профилей есть, иначе `*`).
- Явный `<id>` теперь ищется по всем секциям `driver_hands_profile_*` без учёта регистра (секции в `pSettings` регистрозависимы); при нескольких совпадениях пишется предупреждение и используется первая секция. Если профиль не найден, пишется предупреждение и включается автоопределение.
- Секции профилей валидируются при разборе: пустые `skeleton`, `visual` и `addon` игнорируются с предупреждением; `skeleton` принимается только как 16 шестнадцатеричных цифр; `visual`, состоящий из одних разделителей, тоже игнорируется. Если после проверки у секции не осталось ни одного действительного селектора, в лог пишется отдельное предупреждение, а профиль доступен только для явного выбора.
- Проверка: сборка и запуск игры не выполнялись. После сборки проверить: профиль с `skeleton + addon` и совпадением обоих селекторов важнее профиля с одним `skeleton`, а `skeleton` важнее `visual`, `visual` важнее `addon`; профиль с `skeleton + addon`, где скелет не совпал, но совпал addon, остаётся кандидатом как частичный и уступает профилю с одним совпавшим `skeleton`; `visual` совпадает при другом регистре, с обратными слэшами и без `.ogf`; явный `<id>` находится в другом регистре; секции с пустыми или некорректными селекторами дают предупреждения и не ломают авторежим; профиль без селекторов выбирается только явно; при равном ранге двух секций в логе есть предупреждение и перечень кандидатов.

### Этап 293. Поправка поворота кисти на рычаге КПП в профиле рук

- Причина: профиль не мог изменить `driver_hands_gear_rotation`. После подгонки `left/right_hand_rotation_add` под обод руля кисть альтернативной модели на рычаге КПП оставалась в неверной ориентации, потому что у неё другая локальная система кости кисти.
- Добавлен ключ профиля `gear_rotation_add` (три угла в градусах, по умолчанию `0, 0, 0`) — дополнительный поворот кисти на рычаге в локальной системе выбранной руки, как `driver_hands_gear_rotation`. В `ApplyProfile` он прибавляется к базовому `driver_hands_gear_rotation` машины, поэтому каждая машина сохраняет свою исходную настройку рычага; руль, перехват и `driver_hands_gear_offset` не затрагиваются.
- При включённом `driver_hands_gear_debug` поле `wrist=(...)` в логе показывает итоговые углы рычага уже с поправкой профиля.
- Проверка: сборка и запуск игры не выполнялись. После сборки зайти в машину с рычагом и Gunslinger NewHands, в `[driver_hands_profile_gunslinger_newhands]` подобрать `gear_rotation_add` в локальных осях выбранной руки так, чтобы кисть правильно лежала на рычаге в обоих положениях; убедиться, что руки на руле не изменились, а с `gear_rotation_add = 0, 0, 0` или `driver_hands_profile = none` возвращается исходная поза на рычаге. Проверить на машинах с разными `driver_hands_gear_rotation` и при необходимости с `driver_hands_gear_left_hand = true`.

### Этап 294. Ширина плеч профиля при выключенной ширине машины

- Причина: у машин по умолчанию `driver_hands_shoulder_width = -1` (ширина плеч модели не правится), поэтому `shoulder_width_mul/add` из профиля рук не действовали; задать ширину через `shoulder_width` можно было только абсолютным значением под каждую модель и масштаб.
- В `Load` после проверки bind-позы вычисляется `BindShoulderWidth` — модуль разности X-координат `l_upperarm` и `r_upperarm` в bind-позе модели рук; в `Destroy` значение сбрасывается. При активном профиле `shoulder_width_mul/add` теперь применяются и при выключенной или отсутствующей `driver_hands_shoulder_width`: опорой служит `BindShoulderWidth`. Если задана положительная `shoulder_width` профиля или положительная ширина машины, опорой остаётся она; явная `shoulder_width <= 0` профиля полностью выключает настройку, включая `mul/add`. Положительный итог зажимается в `0.05..2` м, неположительный выключает ширину. Если ширина машины выключена и в профиле не заданы `shoulder_width_mul/add` (значения по умолчанию `1` и `0`), ширина остаётся выключенной.
- В `ApplyProfile` при активном профиле добавлена строка лога `driver hands shoulder: bind=... base=... mul=... add=... effective=...` для подбора множителя и добавки по реальной ширине модели.
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину с Gunslinger NewHands (в логе `driver hands shoulder` значения `bind≈0.4842`, `base=-1`, `effective=-1` при отсутствии `mul/add`), задать в профиле `shoulder_width_mul`/`shoulder_width_add` и убедиться по логу и позе, что плечи меняются относительно bind-ширины; проверить `shoulder_width = 0` (полное отключение даже с `mul/add`), положительные `shoulder_width` и `driver_hands_shoulder_width` машины (опора — они), значения, дающие итог вне `0.05..2`, и отсутствие профиля (`driver_hands_profile = none`).

### Этап 295. Положение кисти на рычаге КПП в профиле рук

- Причина: после подгонки ориентации кисти на рычаге (`gear_rotation_add`) оставалось скорректировать её положение отдельно от руля; общие `left/right_hand_position_add` двигали кисть и на руле, а `driver_hands_gear_offset` задаётся в осях кости рычага конкретной машины, поэтому для общего профиля модели рук не было отдельной поправки положения на рычаге.
- Добавлен ключ профиля `gear_position_add` — дополнительное смещение цели IK кисти на рычаге КПП в метрах в локальной системе выбранной руки при её целевой ориентации (как `left/right_hand_position_add`). В `SolveArms` оно прибавляется к `left/right_hand_position_add` выбранной ключом `driver_hands_gear_left_hand` руки только при активном нахождении на рычаге (`GearActive && GearOffWheel`), с весом `GearBlend` для плавного перехода; на руле, в перехвате и без профиля смещение не применяется. Итоговое смещение переводится в физические метры с учётом масштаба модели так же, как `left/right_hand_position_add`.
- При включённом `driver_hands_gear_debug` в строку `driver hands gear` добавлено поле `gear_pos_add=(...)` со значениями из профиля.
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину с рычагом и Gunslinger NewHands, в профиле задать `gear_position_add` (например, небольшой сдвиг по локальным осям выбранной руки) и убедиться, что кисть на рычаге смещается, а на руле поза не меняется; проверить возврат на руль и перехват без скачков, сумму с `left/right_hand_position_add`, масштаб на машинах с разным `driver_hands_scale`, `gear_position_add = 0` и `driver_hands_profile = none`, а также машину с `driver_hands_gear_left_hand = true` и лог `gear_pos_add=(...)` при `driver_hands_gear_debug = true`.

### Этап 296. Общая система осей большого пальца в профиле рук

- Причина: `thumb_axis_left` и `thumb_axis_right` задавались каждый в локальной системе кости-корня своей руки (`l_finger0`/`r_finger0`), которые в bind-позе развёрнуты по-разному. Поэтому одинаковый вектор в обоих ключах изгибал большие пальцы по-разному, а явный ключ полностью отключал встроенное зеркалирование, и симметрично настроить пару больших пальцев в профиле было невозможно.
- Обе оси `thumb_axis_left/right` теперь задаются в общей системе координат левой кости-корня (`l_finger0`, bind-пространство), аналогично общим поворотам кистей. Левая модельная ось вычисляется как `B_left * V`, правая — как `-Mirror * B_left * V` (ось поворота — псевдовектор), с переводом в локальную систему соответствующей кости-корня. Одинаковые значения в обоих ключах дают зеркально-симметричную пару; если указан только один ключ, вторая рука выводится из него. Если явных ключей нет, сохраняется прежнее встроенное авто-зеркалирование оси правой руки в левую через `Mirror`.
- Разрешение осей вынесено в `ResolveThumbAxes(const Fmatrix& Mirror)` и выполняется в `CalibrateHandOffsets` после вычисления зеркала нейтрального руля, перед `BuildFingerAxes()`. В `SetupFingers` явные оси профиля больше не подставляются до калибровки (обе руки получают встроенные значения по умолчанию). Для `finger_axis_left/right` семантика не менялась: это по-прежнему локальные оси в bind-пространстве кости-корня каждой руки.
- При включённом `driver_hands_regrip_debug` к строке `driver hands thumb axes` (итоговые локальные оси) добавлена строка `driver hands thumb model axes: left=(...) right=(...)` с теми же осями в модельном bind-пространстве для проверки симметрии.
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину с Gunslinger NewHands, в профиле задать одинаковые `thumb_axis_left` и `thumb_axis_right` (например, общий вектор из прежней оси, поднятой в систему левой кости-корня) и убедиться по строке `driver hands thumb model axes`, что левая и правая модельные оси зеркально-симметричны (`right = -Mirror * left`), а большие пальцы сгибаются одинаково на руле, в перехвате и на рычаге; проверить один явный ключ (вторая рука выводится из него), отсутствие явных ключей (прежнее поведение) и что `finger_axis_*` по-прежнему задаются локально для каждой руки.

### Этап 297. Список аддонов в селекторе `addon` профиля рук

- Причина: после отключения `NewHands` файлы `wpn_hand_*.ogf` снова берутся из `GunslingerModBase`, и владельцем OGF становится `GunslingerModBase`. Руки при этом остаются Gunslinger-руками с тем же скелетом, что у NewHands, но другим визуалом, а профиль с `addon = GunslingerModHands` переставал совпадать (`no profile matched`). Объединять такие модели по подписи скелета ненадёжно: у моделей NewHands подписи различаются между собой, а база отличается от них на уровне округления bind-матриц.
- Селектор `addon` теперь принимает список имён аддонов через запятую: пробелы и табуляции вокруг имён отбрасываются, сравнение с аддоном-владельцем OGF регистронезависимое, совпадением считается любое из имён. Значение без единого непустого имени (например, только запятые) игнорируется с предупреждением, как пустой селектор; приоритеты и остальные селекторы не менялись.
- В секции `[driver_hands_profile_gunslinger_newhands]` (`ixr_addons/ixray-definitive-car-pack-addon/configs/misc/vehicles.ltx`) значение изменено на `addon = GunslingerModHands, GunslingerModBase`, поэтому профиль применяется и к NewHands, и к базовым Gunslinger-рукам из `GunslingerModBase`.
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину с Gunslinger-костюмом при отключённом `NewHands`: в логе должен быть `addon GunslingerModBase` и `profile gunslinger_newhands (by addon)`; включить `NewHands` обратно и убедиться, что профиль по-прежнему выбирается с `addon GunslingerModHands`; проверить список с пробелами и в другом регистре, а также значение из одних запятых (предупреждение и игнорирование селектора).

### Этап 298. Wheel-space поправки профиля рук для руля

- Причина: `left/right_hand_rotation_add` композируются в общей системе кисти и не следуют геометрии руля, а `left/right_hand_position_add` задаются в локальной системе кисти. На `gaz24` старые значения давали приемлемую посадку, но на `raf` с другим наклоном руля (примерно на 26°) и радиусом (примерно на 22%) кисти оказывались повёрнуты неверно и не лежали на ободе.
- В `SHandProfile` добавлены wheel-space ключи `left_hand_wheel_rotation_add` и `right_hand_wheel_rotation_add` — дополнительный поворот кисти в градусах в локальных осях нейтрального руля. В `CalibrateHandOffsets` после расчёта `LeftHandOffset`/`RightHandOffset` они применяются через `mulA_43(Add)` только к цели руля; `LeftNeutralLocalRot`/`RightNeutralLocalRot` и поза на рычаге КПП не меняются. Ключи независимы: левый действует на левую кисть, правый — на правую. Старые `left/right_hand_rotation_add` сохранены.
- Добавлены ключи `left_hand_wheel_position_add` и `right_hand_wheel_position_add` — смещение цели IK кисти на ободе в метрах в контактной системе обода: `X` radial (от ступицы к ободу), `Y` tangent (по касательной), `Z` normal (вдоль оси руля). В `BuildTarget` смещение переводится в wheel-local координаты на текущем `LocalAngle` и прибавляется к точке хвата; оно следует радиусу и наклону руля, действует только на цель руля, а переход на рычаг и обратно получает его через обычный blend/cached pose. Старые `left/right_hand_position_add` сохранены.
- При `driver_hands_regrip_debug` добавлены строки `driver hands wheel neutral` (оси нейтрального руля в системе хвата, нормаль плоскости и нормаль зеркала), `driver hands wheel add` (значения wheel-space поправок профиля) и `driver hands wheel grips` (углы, радиусы и Z хвата).
- Профиль `[driver_hands_profile_gunslinger_newhands]` в `configs/misc/vehicles.ltx` переведён на wheel-space поворот: `left_hand_wheel_rotation_add = 54.4201, 43.9442, 22.5786`, `right_hand_wheel_rotation_add = 54.4201, -43.9442, -22.5786`. Значения получены пересчётом прежней общей поправки `70, -30, -10` для `gaz24`, поэтому ориентация кистей на его руле сохраняется. `gear_rotation_add` пересчитан на `-98.3246, -101.3865, -147.1674`, чтобы с учётом базового `driver_hands_gear_rotation = 30, 0, 0` сохранить прежнюю ориентацию правой кисти (рука переключения по умолчанию) на рычаге `gaz24` после удаления общей поправки из нейтрального поворота; для машин с другой рукой переключения или другим базовым поворотом рычага его нужно подобрать заново. `left/right_hand_position_add` и `gear_position_add` пока оставлены локальными.
- Проверка: сборка и запуск игры не выполнялись. После сборки проверить на `gaz24`, что посадка рук на руле и рычаге визуально не изменилась; на `raf` — что кисти лежат на ободе и правильно повёрнуты; включить `driver_hands_regrip_debug` и проверить строки `driver hands wheel neutral/add/grips`; убедиться, что wheel-space поворот не меняет позу на рычаге при том же `gear_rotation_add`, а wheel-space смещение не смещает цель на рычаге и плавно проходит переход; проверить `driver_hands_profile = none` и старые ключи `left/right_hand_rotation_add` для обратной совместимости.

### Этап 299. Эталонная анатомическая калибровка профиля рук

- Причина: wheel-space поправки этапа 298 дали лишь частичную унификацию — они применяются поверх `driver_hands_left/right_hand_rotation` конкретной машины, которые подобраны под штатные руки и не связаны с геометрией руля единым правилом. Остаточное расхождение ориентации кисти относительно руля между `gaz24` и `raf` составляло около 28° (со старыми ключами около 36°), причём даже у штатных рук в конфигах этих машин относительная ориентация различается примерно на 22°.
- В `SHandProfile` добавлены ключи `anatomical_calibration` (bool) и явные `left_hand_anatomy_rotation` / `right_hand_anatomy_rotation` (градусы XYZ в модельной системе). Явный ключ переопределяет авто-расчёт для своей руки и включает калибровку этой руки даже без `anatomical_calibration`.
- После `SetupFingers` в `Load` вызывается `BuildAnatomicalCalibration`: по bind-позе модели рук строятся анатомические фреймы кистей (направление от `l_hand`/`r_hand` к среднему оснований `bip01_*_finger1..4`, ось index↔pinky и нормаль ладони). Эталонные bind-матрицы кистей и анатомические фреймы штатной `wpn_hand_01` (по координатам `l_hand`/`r_hand` и оснований пальцев) зашиты в движок; постоянный поворот модели `P = S_alt^T * S_stock`. Для Gunslinger-рук авто-расчёт даёт `P` левой кисти примерно `-0.019, 36.270, -3.082`, правой — `-0.019, -36.270, 3.082` (зеркальная пара); этот поворот близок к прежней ручной посадке на `gaz24` в пределах ~12.5°. Если нужные кости не найдены, калибровка этой руки отключается с предупреждением в логе.
- В `CalibrateHandOffsets` при включённой калибровке базовая ориентация машины `C` переводится в модельную ориентацию штатной кисти `B_stock^-1 * C * B_stock`, умножается на `P`, а затем переводится в оси кости альтернативной кисти `B_alt * P * R_stock`. Для правой руки сохраняется штатное зеркалирование по плоскости нейтрального руля: `R_stock_right = Mirror * B_stock^-1 * C_right * B_stock * Mirror`, затем `B_alt_right * P_right * R_stock_right`. При отключённой калибровке остаётся прежний путь. `left/right_hand_rotation_add` по-прежнему применяются к общей ориентации до калибровки, а `left/right_hand_wheel_rotation_add` остаются wheel-space остатком после неё.
- При `driver_hands_regrip_debug` добавлена строка `driver hands anatomy: left=auto|explicit|off rotation=(...) right=...` с итоговыми углами `P`.
- Профиль `[driver_hands_profile_gunslinger_newhands]` в `configs/misc/vehicles.ltx` переведён на `anatomical_calibration = true`; wheel-space повороты пересчитаны как остаток, сохраняющий прежнюю посадку на `gaz24`: `left_hand_wheel_rotation_add = -9.5471, -6.0692, 4.7546`, `right_hand_wheel_rotation_add = -9.5461, 6.0703, -4.7547`. `gear_rotation_add` пересчитан на `-70.2181, 6.5373, 15.6284`, чтобы с учётом базового `driver_hands_gear_rotation = 30, 0, 0` сохранить прежнюю ориентацию правой кисти на рычаге `gaz24` после изменения нейтральной ориентации кисти.
- Проверка: сборка и запуск игры не выполнялись. После сборки проверить на `gaz24`, что посадка рук на руле и рычаге визуально не изменилась; на `raf` — что ориентация альтернативных рук относительно руля стала ближе к штатной; включить `driver_hands_regrip_debug` и проверить строку `driver hands anatomy`; обнулить wheel-space остатки и убедиться в чистой привязке к штатной анатомии; проверить явный ключ `left/right_hand_anatomy_rotation` и предупреждение при отсутствии костей пальцев.

### Этап 300. Удаление старых hand-local ключей и переименование wheel-space ключей

- Причина: после появления wheel-space ключей и анатомической калибровки старые `left/right_hand_rotation_add` (общая локальная система кисти) и `left/right_hand_position_add` (локальная система кисти, руль и рычаг) стали лишними: для руля достаточно wheel-space остатков, а для рычага есть отдельные `gear_rotation_add` и `gear_position_add`. Длинные имена `left/right_hand_wheel_rotation_add` и `left/right_hand_wheel_position_add` заменены старыми короткими.
- В `SHandProfile` удалены старые поля `LeftHandRotationAdd*`/`RightHandRotationAdd*` (common frame) и `LeftHandPositionAdd`/`RightHandPositionAdd` (hand-local). Поля wheel-space поворотов переименованы в `LeftHandRotationAdd*`/`RightHandRotationAdd*`, поля позиции на ободе — в `LeftHandPositionAdd`/`RightHandPositionAdd`; их смысл и применение не изменились: поворот — остаток в осях нейтрального руля после калибровки, позиция — смещение в контактной системе обода (radial/tangent/normal), оба только на руле.
- В `ReadProfileValues` ключи читаются под именами `left/right_hand_rotation_add` и `left/right_hand_position_add`; старые общие повороты в `CalibrateHandOffsets` больше не компенсируются (`ComposeCommonAdd` удалён), а `left/right_hand_position_add` больше не применяются к рычагу (в `SolveArms` для рычага остаётся только `gear_position_add`).
- В профиле `[driver_hands_profile_gunslinger_newhands]` (`configs/misc/vehicles.ltx`) ключи переименованы в `left/right_hand_rotation_add` и `left/right_hand_position_add`; значения и закомментированное состояние поворотов сохранены.
- Проверка: сборка и запуск игры не выполнялись. После сборки убедиться, что `left/right_hand_rotation_add` и `left/right_hand_position_add` работают на руле после анатомической калибровки и не меняют позу на рычаге; на рычаге действуют только `gear_rotation_add` и `gear_position_add`; старые ключи `left/right_hand_wheel_*` больше не читаются.

### Этап 301. Автоматическая анатомическая калибровка позиции рук

- Причина: одной калибровки поворота `P` недостаточно: у альтернативных моделей другой вынос оснований пальцев от запястья. В bind-позе длина якоря запястье→среднее оснований `bip01_*_finger1..4` у штатной `wpn_hand_01` равна `0.0658979509` слева и `0.0658978272` справа в модельных единицах, а у Gunslinger NewHands — около `0.129034`; после масштаба профиля (`driver_hands_scale = 1.05`, `scale_factor = 0.64`, итоговый `Scale = 0.672`) штатный якорь занимает около `0.06919` м, альтернативный — около `0.08671` м. Из-за разницы около `1.75` см кисть садилась на обод/рычаг не по штатной геометрии даже при правильном повороте.
- В `SHandProfile` добавлены булева автокалибровка позиции `anatomical_position_calibration` (по умолчанию `false`) и явные ключи `left_hand_anatomy_position` / `right_hand_anatomy_position` — вектор в метрах в локальных осях соответствующей кисти при целевой ориентации. Явный ненулевой ключ переопределяет авто-расчёт и включает калибровку этой руки даже без флага профиля, нулевой вектор отключает её для этой руки. Калибровка позиции независима от `anatomical_calibration` (автоповорот `P`): флаги и явные ключи поворота и позиции действуют раздельно.
- `BaseScale` сохраняет `driver_hands_scale` машины после зажима и до `ApplyProfile`/`scale_factor`; итоговый `Scale` учитывает `scale_factor`. `BuildHandAnatomyFrame` теперь также возвращает `AnchorLocal` — вектор от запястья к среднему оснований пальцев в локальных осях кости кисти; его длина `AnchorLength` измеряется в модельных единицах. Автосмещение считается как `AnchorLocal * ((StockAnchorLength * BaseScale - AnchorLength * Scale) / AnchorLength)` в метрах. Для Gunslinger NewHands это примерно `left = (-0.017483, -0.000993, -0.000498)`, `right = (-0.017483, -0.000993, 0.000498)`.
- В `SolveArms` авто/явное `AnatomyPosition` применяется к цели запястья на руле через `HandRotation.transform_dir` до `RegripLift` (то есть следует текущей ориентации кисти на ободе, включая перехват), а для рычага — к `GearTargetLocal` через `GearTargetLocal.transform_dir` с переводом метров в модельные единицы `1/Scale` до `BlendHandTargets`. Ручные `left/right_hand_position_add` и `gear_position_add` остаются остаточной доводкой поверх автосмещения.
- Исправлено двойное масштабирование `gear_position_add` в `SolveArms`: `Target` после `HandsInverse`/`GripInverse` уже содержит масштаб `1/Scale`, поэтому `Target.transform_dir(Shift, PositionAdd)` сразу даёт модельный сдвиг; повторное деление на `Scale` убрано (`Target.c.add(Shift)`). Смещения профиля теперь действительно задаются в физических метрах и одинаково работают при любом `Scale`.
- При `driver_hands_regrip_debug` добавлена строка `driver hands anatomy position: left=auto|explicit|off offset=(...) anchor=(stock, alt) right=... scale=(BaseScale, Scale)` с режимом, итоговым смещением, отрендеренными длинами якорей и масштабами.
- Проверка: сборка и запуск игры не выполнялись. После сборки включить `anatomical_position_calibration = true` в профиле Gunslinger, проверить по логу `driver hands anatomy position` значения `offset≈(-0.0175, -0.0010, ±0.0005)` и `anchor≈(0.0692, ...)`, посадку кистей на руле (`gaz24`, `raf`), в перехвате и на рычаге КПП; сравнить с `anatomical_position_calibration = false` (смещение пропадает), с явными `left/right_hand_anatomy_position` (включая нулевой вектор для отключения одной руки) и без `anatomical_calibration`; проверить остаточные `left/right_hand_position_add` и `gear_position_add` на машинах с разным `driver_hands_scale` и `scale_factor`, отсутствие двойного масштабирования `gear_position_add`, а также машину с `driver_hands_gear_left_hand = true` и предупреждение при отсутствии костей пальцев.

### Этап 302. Автоматическая ось сгиба большого пальца по bind-цепочке

- Причина: у Gunslinger-рук (`wpn_hand_13`, base и NewHands) встроенная ось большого пальца после зеркалирования оказалась противоположна нормали плоскости bind-цепочки `l/r_finger0 → finger01 → finger02` (`dot ≈ -0.894`), а явный `thumb_axis_right = 0, -0.5, 1` в профиле был наклонён к ней примерно на 53° (`dot ≈ -0.598`). Из-за этого отрицательный `finger_angle_add` большого пальца (`-13`, итого `-9°` на сегмент для `gaz24`) не сгибал, а отводил корень пальца в сторону, и обхват руля получался слишком широким. У самой модели bind-цепочка большого пальца уже согнута сильнее штатной (`26.04°` против `12.78°` между сегментами), а корень отведён вбок заметнее (`across ≈ 0.582` против `0.284` у штатной).
- В `CCarDriverHands::ResolveThumbAxes` при отсутствии явных `thumb_axis_left/right` ось теперь вычисляется из bind-позы: нормализованное векторное произведение направлений `finger0 → finger01` и `finger01 → finger02` каждой руки (нормаль к плоскости сгиба цепочки). Положительный угол вокруг этой оси сгибает палец в сторону авторского bind-изгиба (curl), отрицательный — разгибает. Если цепочка одной руки отсутствует или почти прямая (синус угла `≤ 0.05`), ось этой руки выводится из оси другой через `-Mirror`, как у явного общего ключа. Если непригодны обе цепочки, остаётся прежний fallback: зеркалирование встроенной локальной оси правой руки в левую.
- Явные `thumb_axis_left/right` сохранены и по-прежнему переопределяют авто-ось (общая система левой кости-корня `l_finger0`, одинаковые значения дают зеркальную пару); при наличии хотя бы одного явного ключа авто-вычисление не используется. Комментарии в `SetupFingers` и `ThumbAxisExplicit` обновлены; документация профиля дополнена описанием авто-оси, знака угла и fallback.
- В профиле `[driver_hands_profile_gunslinger_newhands]` (`configs/misc/vehicles.ltx` аддона карпака) закомментирован явный `thumb_axis_right = 0, -0.5, 1`, чтобы включилась авто-ось, а добавка большого пальца в `finger_angle_add` изменена с `-13` на `+8` (`8, 5, -10, -7, -5`): для `gaz24` (`driver_hands_finger_thumb = 4`) это даёт `12°` на сегмент в сторону сгиба. Значение `+8` — стартовое для визуальной доводки: если палец перегнут, уменьшить к `+4`; если обхват всё ещё широкий — увеличить (при авто-оси `root_across` падает с `0.582` при `0°` до `0.479` при `+8°` и `0.307` при `+20°`, а `mid_across` меняется с `0.217` до `-0.035` и `-0.403`).
- Проверка: сборка и запуск игры не выполнялись. После сборки войти в машину с Gunslinger-руками, включить `driver_hands_regrip_debug` и убедиться по строкам `driver hands thumb model axes`, что ось каждой руки соответствует bind-плоскости (положительный угол сгибает большой палец, отрицательный разгибает), а на `gaz24`/`raf` корень большого пальца подогнут к ободу и обхват стал плотнее; сравнить `finger_angle_add` `+4`/`+8`/`+12` для большого пальца, явный `thumb_axis_*` (переопределяет авто) и `driver_hands_profile = none` (прежнее поведение); проверить обе руки, перехват и рычаг КПП, а также модель без цепочки большого пальца (fallback без падения).

### Этап 303. Пересчёт ориентации кисти на рычаге КПП в осях откалиброванной модели

- Причина: `driver_hands_gear_rotation` авторски задан в локальной системе выбранной руки штатной модели `wpn_hand_01`. Для калиброванной альтернативной руки (`anatomical_calibration` или явный `left/right_hand_anatomy_rotation`) локальные оси кисти повёрнуты иначе, поэтому `W * Neutral` давал неверную ориентацию кисти на рычаге на разных машинах; профиль компенсировал это грубым локальным `gear_rotation_add = -60, 0, 0`, неверным для других машин и левой руки (`tractor`/`dt75` с `driver_hands_gear_left_hand = true`).
- В `CCarDriverHands` добавлены `GearRotationFrame[2]`, `GearRotationFrameInverse[2]` и `GearRotationFrameValid[2]`. В `CalibrateHandOffsets` для каждой откалиброванной руки вычисляется `Q = HandRot * Calibration * StockHandBindRotation(Left)^-1` (где `HandRot` — bind-ориентация `l_hand`/`r_hand` загруженной модели, `Calibration` — `P` анатомической калибровки, `StockHandBindRotation` — bind-ориентация соответствующей штатной кисти). В `SolveArms` поворот рычага `W = driver_hands_gear_rotation + поправка профиля` переводится в локальные оси модели как `L = Q * W * Q^-1` и применяется к нейтральной позе `L * Neutral`; алгебраически это `K * B_stock^-1 * W * C_local * B_stock`, то есть анатомически та же поза, что у штатной руки. Для некалиброванных рук (включая `driver_hands_profile = none`) сохранена прежняя формула `W * Neutral`. Флаги сбрасываются в `BuildAnatomicalCalibration` и `Destroy`.
- В `SHandProfile` добавлены раздельные ключи `left_gear_rotation_add` / `right_gear_rotation_add` и `left_gear_position_add` / `right_gear_position_add`. Они читаются через `line_exist` и заменяют для своей руки общие `gear_rotation_add` / `gear_position_add` (явный нулевой вектор отключает общую поправку для этой руки), что позволяет в одном профиле отдельно настроить машины с правой и левой рукой переключения. Общие ключи без side-переопределения работают как раньше; оба поворота складываются с базовым `driver_hands_gear_rotation` машины. В `ApplyProfile` выбранные значения попадают в `GearRotation` и `Profile.GearPositionAdd`, поэтому `driver_hands_gear_debug` показывает итог для выбранной руки.
- При `driver_hands_regrip_debug` добавлена строка `driver hands gear frame: left=calibrated|local right=calibrated|local`.
- В профиле `[driver_hands_profile_gunslinger_newhands]` аддона карпака (`configs/misc/vehicles.ltx`) `gear_rotation_add = -60, 0, 0` закомментирован: после пересчёта через `Q` он больше не требуется, а остаточную доводку для конкретных машин/рук следует задавать через общие или side-ключи.
- Документация профиля (`docs/engine/transport-cars-ext-spec.md`) дополнена описанием матрицы `Q`, правила `L = Q * W * Q^-1`, новых side-ключей и обновлённым примером.
- Проверка: сборка и запуск игры не выполнялись. После сборки зайти в машины с Gunslinger-руками и включить `driver_hands_regrip_debug`/`driver_hands_gear_debug`: в логе должно быть `driver hands gear frame: left=calibrated right=calibrated`; на `gaz24` и `raf` кисть на рычаге должна лежать как у штатной модели без `gear_rotation_add`; сравнить машины наследуемые от `m_car_base` (`driver_hands_gear_rotation = 30, 0, 0`), `gaz21`/`moskvich` (подрулевой рычаг, `45, 25, 0`), `gaz66` (`50, 30, -55`) и леворульные `tractor`/`dt75` (`0, -25, 0`, `driver_hands_gear_left_hand = true`); проверить `left/right_gear_rotation_add` и `left/right_gear_position_add` (включая явный `0, 0, 0` для одной руки), `driver_hands_profile = none` и некалиброванную модель рук (должна остаться прежняя локальная формула).

### Этап 304. Визуальные гусеницы ДТ-75

- В `CarTracks.cpp` лента из прямого ряда костей огибает колёса с учётом перемещения подвески и радиусов коллизий. Верхняя ветвь провисает между опорами. Короткая лента растягивается. Вращение выбранного колеса задаёт направление и скорость. Физических тел для звеньев нет.
- В Car Pack у `veh_dt75_u_01` включён только `track_left`. Подготовка модели, параметры радиусов и подключение второго борта описаны в `docs/docs/main/ru/gameplay/general/transport.md`.
- Численно проверены геометрия исходного OGF, проход на один шаг, смещение катка и нехватка длины. Сборку и игру не запускали. В игре проверить спавн и загрузку, вращение вперёд и назад, пробуксовку, остановку, неровности и опору на оба верхних ролика. Сверить глубину грунтозацепов и провисание на стоящем тракторе. Проверить машину без `tracks`.

### Этап 305. Синхронизация гусеницы со звёздочкой

- Все колёса борта используют общий список и поправку радиуса. При заданном числе зубьев радиус зацепления рассчитывается из шага траков. Пальцы на дуге звёздочки следуют её углу. Провисание и растяжение распределяются по свободной части ленты.
- Для ДТ-75 проверен численный расчёт с 22 костями по два трака, 13 зубьями, прямым и обратным вращением и смещением катка. Сборку и игру не запускали. В игре сверить фазу пазов после нескольких оборотов, положение на верхних роликах и движение задним ходом. Жёсткая пара траков даёт приближённую посадку.

### Этап 306. Бортовой поворот ДТ-75

- Параметр `track_turn_factor` в `[car_definition]` включает ограничение скорости ведущих колёс внутреннего борта под тягой. Стороны определяются по X костей в исходной позе. Скорость берётся с опорных колёс внешнего борта с учётом физических радиусов. При отсутствии подходящих контактов используется продольная скорость корпуса. Нарастание и возврат зависят от шага физики и `steering_speed`.
- Для ДТ-75 выбрано `0.7` при `steering_speed = 0.53`. Обе стороны работают при одной визуальной гусенице. В модели и конфиге проверены 16 уникальных ведущих и 16 тормозящих колёс. Отдельно проверена арифметика поворота при 50, 100 и 150 Гц.
- Сборку и игру не запускали. После сборки проверить `level_selftest physics_track_steering` и езду на ДТ-75. Проверить трогание с зажатым поворотом, оба направления движения, перекладку, отпускание руля, смену передачи, ручник и вывешивание катков. Сравнить с `track_turn_factor = 0` и обычной колёсной машиной.

### Этап 307. Синхронизация колёс каждого борта

- В `[car_definition]` ДТ-75 включён `track_drive = true`, сохранён текущий `track_turn_factor = 1`. При одной видимой гусенице зеркальная звёздочка получает тот же эффективный радиус привода. Для ДТ-75 он равен 0,3776 м. Визуальный делительный радиус остаётся 0,3813 м.
- После шага физики оба борта согласуют скорости с учётом тензоров инерции и реакции общего корпуса. Дополнительных суставов нет. В xrPhysics добавлен расчёт отклика на угловой импульс для ODE и Box3D. Бортовой поворот берёт скорость внешней ленты.
- В отдельной численной модели проверены скорости, баланс углового импульса и энергии в 400 случаях. Сборку и игру не запускали. Проверить `level_selftest physics_track_drive`, старт и остановку, накат, ручник, задний ход, поворот в обе стороны, вывешивание одного катка и всего борта, сон после остановки на 50 и 100 Гц. Сравнить с `track_drive = false` и обычной машиной.

### Этап 308. Принудительное торможение внутренней гусеницы

- При включённом `track_drive` тормозной импульс ограничивает фактическую скорость внутренней ленты с учётом инерции колёс и реакции корпуса. Он действует под тягой и накатом при работающем двигателе. При полном повороте с `track_turn_factor = 1` под тягой штатный тормозной момент помогает удерживать остановленный борт. Отпускание клавиши и смена стороны снимают прежнее принудительное торможение.
- Проверены 1200 сценариев отдельной численной модели. Сборку и игру не запускали. Проверить `level_selftest physics_track_drive` и `level_selftest physics_track_steering`. На ДТ-75 при 50 и 100 Гц проверить начало поворота на высокой передаче под тягой и накатом, отпускание, быструю смену стороны, задний ход, обычный тормоз и ручник. Сравнить поведение ленты и корпуса на твёрдом и скользком покрытии.

### Этап 309. Перераспределение тяги при бортовом повороте

- Под тягой при синхронизированных лентах момент каждого ведущего колеса масштабируется после расчёта передачи и дифференциала. При полном повороте с `track_turn_factor = 1` внешний борт получает двойной приводной момент, внутренний удерживается тормозами. Накат, обычное торможение и ручник не получают усиления.
- Расширен `physics_track_steering`. После сборки сравнить моменты на обоих бортах под тягой на прямой, в поворотах вперёд и назад и после отпускания клавиши. Сборку и игру не запускали.

### Этап 310. Порог скорости бустов руления

- В `CCar` добавлено поле `m_steer_speed_boost_threshold` (км/ч, по умолчанию `10`), читаемое из секции машины `vehicles.ltx` ключом `steer_speed_boost_threshold`; отрицательные значения зажимаются в `0`, нечисловые оставляют `10`.
- Порогом заменены обе зашитые проверки `GetSpeedKmH() > 10.f` в `CCar::OnKeyboardHold`: выбор расчёта `steer_speed_boost`/`steer_spin_boost` и выбор применяемого буста при обновлении угловой скорости. В `CCar::DrawCarInfo` тем же порогом заменены условия вывода `steer_boost` и `spin_boost`, чтобы HUD совпадал с фактическим выбором.
- Проверено по коду: других потребителей этого порога нет. В `CCar::UpdateEngineSoundState` есть отдельное условие `GetSpeedKmH() > 10.f` для переключения передачи вниз — это независимый порог, он не изменён. Константы `0.002` и `20.f` в формулах boost тоже не порог и не тронуты.
- В `[m_car_base]` `vehicles.ltx` добавлен ключ `steer_speed_boost_threshold = 10`; сборка и игра не запускались. После сборки проверить смену `steer_boost`/`spin_boost` при пересечении порога и при переопределении ключа в секции машины.

### Этап 311. Обороты двигателя с внешнего борта при повороте

- `DriveWheelsMeanAngleRate` при ненулевом `TrackSteering` усредняет `ASpeed()` только ведущих колёс внешнего борта (`TrackSide * TrackSteering < 0`) с сохранением знака для заднего хода; на прямой и при отсутствии подходящих колёс используется прежнее среднее по всем ведущим колёсам. Через эту функцию обороты двигателя, расчёт передачи CVT и строка `Wheels drive rate` в отладочной информации следуют за быстрым бортом.
- Скорость на приборной панели и звук whine по-прежнему используют отдельные средние по обоим бортам. Сборку и игру не запускали. После сборки проверить на ДТ-75 поворот вперёд и назад: обороты и переключения передач следуют за внешним бортом, после отпускания руля возвращается усреднение; сравнить с `track_turn_factor = 0` и обычной колёсной машиной.

### Этап 312. Ограничение steer_speed_boost задним ходом

- В `CCar::OnKeyboardHold` расчёт обратной связи `steer_speed_boost` больше не пропускается при движении назад: направление определяется продольной скоростью, `fwp`/`bkp` используются только как fallback при нулевой продольной скорости. Знак угловой скорости корпуса приводится к направлению движения (`TurnRate = omega * (reverse ? -1 : 1)`), поэтому поворот/контрповорот и компенсации `steer_turn_*` работают одинаково вперёд и назад.
- Условие `velocity.dot(k) > 0 || fwp` заменено на направление движения вместе с ненулевой продольной скоростью; переворот знака и множитель `-0.5` заднего хода теперь применяются к `boost_left`/`boost_right` после компенсаций и ограничений по направлению движения, в том числе при зажатом вперёд на заднем ходу.
- Для машин с `steer_turn_compensation_max = 0` (включая `[m_car_tracked]`) буст задним ходом, как и вперёд, обнуляется при достижении предельной угловой скорости. Формула и коэффициенты для движения вперёд, ветка `steer_spin_boost` и конфиги не менялись. Сборка и игра не запускались. После сборки проверить на ДТ-75 задний ход с полным рулём влево/вправо: машина поворачивает в ожидаемую сторону, `steer_boost` в `rs_car_info` спадает по мере раскрутки, самопроизвольного закручивания нет; сравнить с поворотом вперёд и с `steer_speed_boost = 0`.

### Этап 313. Симметричные цели поворота и средние обороты всех ведущих колёс

- Причина: при бортовом повороте без `steer_speed_boost` снижалась только целевая скорость внутреннего борта, а обороты двигателя следовали за внешним бортом, поэтому поворот ДТ-75 оставался вялым, особенно при `track_turn_factor = 0.7`.
- В `CarTrackSteering::MotorTarget` отрицательный `SideInput` теперь задаёт внешний борт: снижение внутренней цели компенсируется таким же повышением внешней, поэтому сумма модулей целевых скоростей сохраняется и равна `2 * |Normal|`. Положительный `SideInput` по-прежнему уменьшает внутреннюю цель с учётом `OuterSpeed / Radius` и `Factor`; нулевой, нулевой радиус и неположительный `Factor` возвращают `Normal`, а знак следует за `Normal` для переднего и заднего хода.
- Добавлен `CarTrackSteering::DriveTarget`: при синхронизированных лентах он использует `TrackSide * TrackSteeringBrake()` с прежним нарастанием, иначе при `TrackTurnFactor > 0` — `TrackSide * TrackSteering`, иначе возвращает `Normal`. `CCar::SWheelDrive::Drive` переведён на него, поэтому симметричное перераспределение целей действует и без `track_drive`, а при `track_drive = true` согласовано с тормозным импульсом.
- `CCar::DriveWheelsMeanAngleRate` снова усредняет `ASpeed()` всех ведущих колёс без отдельной выборки внешнего борта: обороты двигателя, передача CVT и строка `Wheels drive rate` в отладочной информации следуют за средней скоростью обоих бортов. Скорость на приборной панели и звук whine по-прежнему считаются отдельно.
- `ValidateTrackSteeringForTest` расширен проверками внутренней и внешней цели (`1.2` и `14.8` м/с при обычной цели `8` м/с), сохранения суммы модулей, частичного руления, ограничения по `OuterSpeed`, ранних выходов, переднего и заднего хода, а также обеих ветвей `DriveTarget`. Сборку и игру не запускали.
- После сборки проверить `level_selftest physics_track_steering`: на ДТ-75 в повороте без `steer_speed_boost` внешний борт активнее раскручивается, обороты и переключения передач лежат между бортами и падают при замедлении внутреннего, поворот вперёд и назад симметричен; сравнить с `track_turn_factor = 0` и обычной колёсной машиной.

### Этап 314. Ноги от первого лица в машине

- В секцию машины `vehicles.ltx` добавлен ключ `driver_first_person_legs` (`auto`/`none`/`on`, по умолчанию `auto` при отсутствии ключа). Неизвестное значение пишется в лог как `! CCar [<секция>]: driver_first_person_legs = "<значение>" is unknown, using auto` и заменяется на `auto`. В первом лице на любом месте машины локальный актёр показывает модель из `legs_visual` вместо штатной модели; в третьем лице, на турели и у нелокального владельца остаётся обычная модель.
- Новый компонент `CCarDriverLegs` (`Car/CarDriverLegs.*`) сам загружает модель и владеет её кинематикой. Секция выбирается по порядку: HUD текущего аутфита (`PlayerHudSection`), текущая секция `player_hud`, затем `player_hud_default` из `[actor]` (по умолчанию `actor_hud`); имя аддона не проверяется. `auto` требует непустой `legs_visual` и существующий OGF в VFS (отсутствующий файл пропускается молча); `on` берёт первую секцию с непустым `legs_visual` и при отсутствии файла или скелета пишет ошибку в лог и остаётся на обычной модели (если секции с `legs_visual` нет — однократное предупреждение без повторных загрузок); `none` всегда выключает ноги. Результат выбора кэшируется по `pSettings`, HUD-секции аутфита, текущей HUD-секции и режиму.
- Поза каждый кадр копируется со скелета актёра по именам костей (отсутствующие у актёра пропускаются) и рисуется в HUD-проходе после рук в `OnHUDDraw`; скопированные трансформы сохраняются как есть, без пересчёта `bip01_spine` и его поддерева по bind-позе, поэтому корпус модели ног повторяет изгиб и доворот торса обычной модели актёра. Ранее вызов `Bone_Calculate` для `bip01_spine` после копирования сбрасывал торс и потомков в bind-позу: колбэки актёра (в том числе доворот торса `VehicleSpineCallback`) на модель ног не переносятся, поэтому тело выглядело жёстким. Учитывается `driver_first_person_escape_angle` (`m_vehicle_visual_rotation`), а при отсутствии поддержки поворота поддерева рендерером поворот применяется ко всей модели. Активность требует локального актёра, первого лица, `m_show_legs > 0`, `VehiclePoseReady`, наличия визуала и отсутствия `mcClimb`. При активных ногах обычная модель скрыта, кости не сворачиваются (`UpdateDriverBoneHidePositions` выходит рано), видимость возвращается при смене режима/камеры/выходе из машины. `legs_shift_delta`/`m_fLegs_shift` в машине не применяются (сдвиг включается только при отсутствии `Holder`), пешее поведение не изменено.
- Жизненный цикл: `LoadDriverLegs()` в `attach_Actor` (для нелокального актёра уничтожает модель), `UpdateDriverLegs()` в `UpdateEx` (перезагрузка при смене секции/режима и обновление видимости при смене активности), `DestroyDriverLegs()` в `detach_Actor`, `net_Destroy` и `net_Relcase`.
- Сборку и игру не запускали. После сборки проверить: машина с `legs_visual` в HUD аутфита или `actor_hud` — ноги видны в первом лице на водительском и пассажирских местах, корпус ног повторяет наклон и доворот торса (`bip01_spine` не застывает в bind-позе, как у обычной модели в третьем лице), в третьем лице показывается обычная модель; смена аутфита и `driver_first_person_legs` (`auto`/`on`/`none`) на ходу; `on` без OGF/секции пишет лог и не ломает модель; турель, `mcClimb`, `m_show_legs = 0`, выход из машины и смена камеры возвращают штатную видимость; у других клиентов/нелокального владельца модель обычная; пешие ноги не изменились.

### Этап 315. Аддитивные поправки анатомической калибровки рук

- Причина: ключи `left/right_hand_anatomy_rotation` и `left/right_hand_anatomy_position` полностью заменяли автоматический расчёт для своей руки, поэтому при включённой авто-калибровке нельзя было задать небольшую остаточную поправку к ней, а нулевой `anatomy_position` отключал авто-расчёт. Теперь это поправки поверх авто-калибровки; при выключенной или недоступной авто-калибровке они отсчитываются от единичного поворота/нулевого смещения и тем самым сохраняют прежнюю ручную настройку.
- В `BuildAnatomicalCalibration` авто-расчёт поворота и позиции больше не пропускается при наличии явных ключей: итоговое смещение запястья равно `AutoPosition + ExplicitPosition` в метрах в локальных осях кисти. Ненулевая явная поправка позиции включает `AnatomyPositionActive`, нулевая не отключает авто-расчёт; при выключенной авто-калибровке и нулевой поправке позиция остаётся неактивной. При отсутствии нужных костей автоматический расчёт руки по-прежнему отключается с предупреждением в логе, а явная поправка продолжает действовать.
- В `CalibrateHandOffsets` явный `left/right_hand_anatomy_rotation` больше не заменяет авто-ветку: итоговый `P` равен `P_auto * Δ` (поправка применяется после авто-калибровки в порядке матриц движка), а при выключенной или недоступной авто-калибровке — `Δ`. Нулевая поправка не включает калибровку при выключенной авто и не отключает её при включённой; через `P` по-прежнему пересчитываются `LeftNeutralLocalRot`/`RightNeutralLocalRot`, `GearRotationFrame` (`Q`) и поза на рычаге КПП.
- В отладочных строках `driver hands anatomy` и `driver hands anatomy position` режим теперь может быть `auto+explicit`; `auto` и `explicit` остаются для одной активной составляющей, `off` — когда ничего не действует. Обновлены `docs/engine/transport-cars-ext-spec.md`, пример профиля и комментарии в `configs/misc/vehicles.ltx`.
- Совместимость: для профилей, где явный ключ задан без авто-калибровки (`anatomical_calibration = false` / `anatomical_position_calibration = false`), поведение и значения прежние. При одновременном включении авто-калибровки и явного ключа раньше ключ переопределял авто, теперь он складывается с ним; такие конфиги нужно перевести на разностные значения или отключить авто-флаг. Активный профиль карпака `[driver_hands_profile_gunslinger_newhands]` использует авто-калибровку без явных anatomy-ключей, поэтому его итоговые значения не изменились.
- Сборка и запуск игры не выполнялись. После сборки проверить: с `anatomical_calibration`/`anatomical_position_calibration` и отсутствующими или нулевыми явными ключами посадка рук не изменилась; с ненулевыми `left/right_hand_anatomy_rotation`/`_position` коррекция применяется поверх авто на руле и рычаге, а в логе режим `auto+explicit`; с выключенными авто-флагами те же ключи работают как ручная калибровка от нуля/единицы (`explicit`); нулевые ключи не отключают авто; при отсутствии костей пальцев пишется предупреждение и явная поправка остаётся.

### Этап 316. Система координат осей пассивного доворота рук

- Причина: активный конфиг задаёт `driver_hands_left_steer_twist_axis = -0.6, 0.22, -0.95` в локальной системе руля, что неудобно подбирать для альтернативной модели кисти: при смене хвата, профиля или поворота кисти ту же локальную ось приходится пересчитывать вручную.
- В `[m_car_base]`/секциях машин добавлен необязательный ключ `driver_hands_steer_twist_axis_space` (`wheel|hand`, по умолчанию `wheel`, как и без ключа). Значение читается без учёта регистра и с обрезкой пробелов; неизвестное значение пишется в лог как `! [<секция>] driver hands: driver_hands_steer_twist_axis_space = "<значение>" is unknown, using wheel` и заменяется на `wheel`. Значение по умолчанию `wheel` сохраняет прежний смысл всех существующих wheel-local осей, включая активные `-0.6, 0.22, -0.95` и `veh_paz`; их значения не менялись.
- В `ReadConfig` оси больше не нормализуются и не подставляются сразу: там сохраняются сырые векторы и флаги явного задания, а разрешение перенесено в `CalibrateHandOffsets` после расчёта `LeftHandOffset`/`RightHandOffset`, включая `left/right_hand_rotation_add` профиля. Нулевой или почти нулевой явный вектор считается незаданным в обоих режимах (раньше явный нулевой правый вектор мог дать вырожденный результат).
- В режиме `wheel` работает прежняя логика: явные оси нормализуются безопасно (`normalize_safe`), отсутствующая сторона получается из заданной зеркалированием X в wheel-local, при отсутствии обеих сторон обе равны `0, 0, 1`. Устаревший `driver_hands_steer_twist_axis` по-прежнему задаёт правую ось.
- В режиме `hand` каждая явная ненулевая ось переводится из локальных осей своей кисти в wheel-local через `HandOffset.transform_dir` (`axis_wheel = axis_hand * HandOffset`) и нормализуется. Если явно задана только одна сторона, недостающая получается зеркалированием X уже в wheel-local; если осей нет, обе равны `0, 0, 1` в wheel-local. Итоговые поля `LeftSteerTwistAxis`/`RightSteerTwistAxis` остаются wheel-local и используются без изменений в `BuildTarget` и `Steering`. В режиме `hand` итоговая ось зависит от модели рук, профиля, анатомической калибровки и `left/right_hand_rotation_add`.
- Отладочная строка `driver hands twist axes` теперь выводит `space=wheel|hand` и итоговые wheel-local оси в обоих режимах. Обновлены `docs/engine/transport-cars-ext-spec.md` (контракт ключей, формула перевода и отладочная строка), этот документ и комментарии/пример в `configs/misc/vehicles.ltx`; активные значения осей не менялись.
- Сборка и запуск игры не выполнялись. После сборки проверить: без нового ключа и с `driver_hands_steer_twist_axis_space = wheel` активные машины (`m_car_base`, `veh_paz`) рисуют руки как раньше, а `driver_hands_regrip_debug` печатает `space=wheel` и прежние оси; с `hand` явная ось, совпадающая с локальной осью кисти (например, вдоль ладони или предплечья), даёт ожидаемое направление доворота на руле при сохранении положения кисти на ободе; при задании только левой или только правой оси вторая сторона зеркальна в wheel-space; при отсутствии осей или нулевых явных векторах обе стороны используют `0, 0, 1`; неизвестное значение ключа пишет предупреждение и работает как `wheel`; `left/right_hand_rotation_add` и смена профиля корректно меняют итоговую wheel-local ось в режиме `hand` и не меняют её в режиме `wheel`.

### Этап 317. Анатомические оси кисти для пассивного доворота (`wrist`)

- Причина: в режимах `wheel` и `hand` значения осей всё ещё зависят от произвольной ориентации модели рук или рулевой колонки и не выражают три анатомических вращения кисти относительно предплечья (сгибание вверх/вниз, наклон влево/вправо и поворот вокруг своей оси). Нужен режим, где наклон руля и посадка кисти учитываются автоматически, а ось задаётся в понятных анатомических осях кисти.
- Ключ `driver_hands_steer_twist_axis_space` расширен значением `wrist` (`wheel|hand|wrist`, по умолчанию `wheel`, как и без ключа). Значение читается без учёта регистра и с обрезкой пробелов; неизвестное значение по-прежнему пишет предупреждение и заменяется на `wheel`. В `CarDriverHands.h` флаг `SteerTwistAxisHandSpace` заменён на `enum class ESteerTwistAxisSpace : u8 { Wheel, Hand, Wrist }`; активные значения конфигов не менялись.
- В `CalibrateHandOffsets` при `Wrist` для каждой руки по bind-позе загруженной модели (`l_hand`/`r_hand` и `bip01_*_finger1..4`) строится существующий анатомический фрейм `BuildHandAnatomyFrame` (`Distal` — запястье→среднее оснований пальцев, `Across` — указательный минус мизинец, `Normal = Distal × Across`). Его оси переводятся в локальные оси кисти обратной bind-ориентацией кисти (`BindPose[HandBone]^-1`), после чего собирается `WristFrame` со строками `X = Across` (сгибание вверх/вниз), `Y = Normal` (наклон влево/вправо), `Z = Distal` (поворот вокруг своей оси); тройка сохраняет правую ориентацию циклической перестановкой исходного фрейма. Итоговое преобразование из анатомических координат в wheel-local: `WristToWheel = MultiplyRow(WristFrame, HandOffset)` (`WristFrame * HandOffset`), поэтому `axis_wheel = axis_wrist * WristToWheel` через `transform_dir` автоматически учитывает наклон руля, анатомическую калибровку, `driver_hands_left/right_hand_rotation` и `left/right_hand_rotation_add` профиля.
- В `ResolveWheelTwistAxis` для `wrist` применяется `Left/RightWristToWheel`, для `hand` — прежний `Left/RightHandOffset`, для `wheel` преобразование не применяется. Семантика сохраняется: нулевой/почти нулевой явный вектор считается незаданным, недостающая сторона зеркалируется по X уже в wheel-local, при отсутствии обеих сторон обе оси равны `0, 0, 1` в wheel-local. Произвольный вектор задаёт одну ось вращения, а не три независимых угла; `driver_hands_steer_twist = 0` по-прежнему полностью выключает доворот. Если для руки не удаётся построить анатомический фрейм (нет костей пальцев или вырождена геометрия), пишется `! [<секция>] driver hands: left|right wrist twist axis needs finger reference bones, using hand axes`, и для этой руки используется `HandOffset` (как в режиме `hand`).
- Отладка: строка `driver hands twist axes` печатает `space=wheel|hand|wrist` и итоговые wheel-local оси; при `wrist` дополнительно выводится `driver hands wrist axes: left bend=(...) side=(...) twist=(...) right bend=(...) side=(...) twist=(...)` — строки `WristToWheel`, то есть анатомические оси в wheel-local (при fallback — локальные оси кисти). Обновлены `docs/engine/transport-cars-ext-spec.md` (значения ключа, определение осей, формула, fallback, отладочные строки) и комментарии/пример `vehicles.ltx`; активные значения ключей не менялись.
- Сборка и запуск игры не выполнялись. После сборки проверить с `driver_hands_regrip_debug = true`: в `wheel` без изменений работают прежние машины и печатаются прежние оси; в `wrist` при явных обеих сторонах, например `left_steer_twist_axis = 0, 0, 1` и `right_steer_twist_axis = 0, 0, 1`, доворот идёт вокруг собственной оси кисти от запястья к пальцам и остаётся на ободе; `1, 0, 0` даёт сгибание/разгибание, `0, 1, 0` — боковой наклон; на машине с наклонённой колонкой и с профилем/`left/right_hand_rotation_add` направление следует за кистью и рулём; при задании только одной стороны вторая зеркальна по X в wheel-local; отсутствие осей или нулевые векторы дают `0, 0, 1` wheel-local; модель без костей `bip01_*_finger1..4` пишет предупреждение и работает через локальные оси кисти; неизвестное значение ключа пишет предупреждение и работает как `wheel`.

### Этап 318. Анатомические оси доворота как единственный режим

- Причина: выбор системы координат осей пассивного доворота больше не нужен — пользователю нужны только анатомические оси кисти относительно предплечья (сгибание вверх/вниз, наклон влево/вправо, вращение вокруг своей оси), автоматически следующие наклону руля и посадке кисти.
- Ключ `driver_hands_steer_twist_axis_space` удалён из кода, документации и конфига: `ReadConfig` больше его не читает и не пишет предупреждений о неизвестном значении, так что оставшаяся в старых конфигах строка игнорируется. Из `CarDriverHands.h` удалены `enum class ESteerTwistAxisSpace` и поле `SteerTwistAxisSpace`; из `configs/misc/vehicles.ltx` удалена активная строка ключа. Активные значения осей не менялись: `driver_hands_left_steer_twist_axis = 0.7, 1, -0.5`, правая закомментирована `-0.6, 0.22, -0.95`, в `[veh_paz]` закомментирована левая `-1.0, 0, -1`.
- В `CalibrateHandOffsets` анатомические фреймы `LeftWristToWheel`/`RightWristToWheel` строятся всегда, и `ResolveWheelTwistAxis` всегда получает их. При отсутствии костей пальцев или вырожденной геометрии остаётся fallback на `HandOffset` с предупреждением `! [<секция>] driver hands: left|right wrist twist axis needs finger reference bones, using hand axes`. Семантика сохранена: нулевой или почти нулевой явный вектор считается незаданным, недостающая сторона зеркалируется по X уже в wheel-local, при отсутствии обеих сторон обе оси равны `0, 0, 1` в wheel-local, а `driver_hands_steer_twist = 0` полностью выключает доворот. Произвольный вектор задаёт одну ось вращения, а не три независимых угла.
- Отладка: строка `driver hands twist axes` теперь печатает только `left=(...) right=(...)` (итоговые wheel-local оси), а строка `driver hands wrist axes` с анатомическим базисом в wheel-local выводится всегда при `driver_hands_regrip_debug`. Обновлены `docs/engine/transport-cars-ext-spec.md` и комментарии/пример `vehicles.ltx`.
- Сборка и запуск игры не выполнялись. После сборки проверить: `driver_hands_regrip_debug = true` печатает `driver hands twist axes: left=(...) right=(...)` и `driver hands wrist axes: ...`; активные `m_car_base` и `veh_paz` рисуют руки с прежними значениями осей; `1, 0, 0` даёт сгибание/разгибание, `0, 1, 0` — боковой наклон, `0, 0, 1` — скручивание вокруг оси кисти; при задании только одной стороны вторая зеркальна по X в wheel-local; отсутствие осей или нулевые векторы дают `0, 0, 1`; модель без костей `bip01_*_finger1..4` пишет предупреждение и использует локальные оси кисти; оставшаяся в старом конфиге строка `driver_hands_steer_twist_axis_space` не влияет на работу и не пишет предупреждений.

### Этап 319. Видимость актёра при взгляде назад из салона

- `CActor::Center` компенсирует `legs_shift_delta` только пешком, как и обработчик корневой кости. Раньше при загруженном `legs_visual` центр сферы на сиденье смещался вперёд без смещения модели, и у предела поворота камера могла отсечь актёра целиком.
- Вне игры на `stalker_hero_stalker_1` при `legs_shift_delta = -0.67`, FOV 75° и горизонтальном взгляде на ±150° смещённая сфера не проходит проверку нижней плоскости. Без смещения камера внутри сферы. После сборки проверить оба предела поворота на месте водителя и пассажира с `driver_first_person_legs = none`, затем выйти и проверить пешие ноги.

### Этап 320. Помощь при бортовом повороте ДТ-75

- После ограничения скорости внутренней ленты корпус получает угловой импульс по недостающей скорости разворота. Ограничение момента учитывает опорные катки обоих бортов, материал и колею. Независимые автомобильные бусты сохранены. В карпаке `track_turn_assist` включён для `veh_dt75`.
- В `ValidateTrackDriveForTest` добавлены проверки знака, насыщения, отсутствия обратного торможения и согласованности разных шагов. После сборки проверить на ДТ-75 с обнулёнными бустами: оба направления вперёд и назад, частичное и полное торможение борта, отпускание, ручник, скользкий грунт и отрыв борта. В `rs_car_info` сравнить скорости лент, цель, фактическую скорость разворота и момент помощи. Затем проверить совместную работу с бустами.

### Этап 321. Суммарное торможение внутренней ленты

- В `[car_definition]` добавлен `track_turn_speed_delta` в км/ч. Фиксированное снижение складывается с процентным до ограничения по нулю. Оба вклада масштабируются командой поворота. При двух нулях бортовое управление отключено. Для ДТ-75 сохранены `0.7` и `0` соответственно для доли и добавки.
- В `ValidateTrackDriveForTest` добавлены проверки раздельного и совместного действия, частичного поворота, остановки и двух нулей. После сборки сравнить скорости лент в `rs_car_info` на малой и большой скорости в обоих направлениях.

### Этап 322. Звуки нитро без салонного приглушения

- Запуск, цикл и выключение нитро обходят салонное снижение громкости и фильтрацию, как звуки КПП. После сборки проверить при низком `interior_volume`: включить и выключить нитро в салоне, сменить камеру во время цикла, открыть и закрыть дверь.

### Этап 323. Визуальное смятие шин в R4

- Настройки `tire_deformation`, `tire_rim_radius_factor` и `tire_bulge_factor` читаются из `[wheels_params]` и секций отдельных колёс. По умолчанию эффект выключен. Для проверки включён на ГАЗ-66 в Car Pack.
- За шаг физики выбирается один опорный контакт с уровнем. Плоскость восстанавливается по нижней границе цилиндра вдоль нормали и глубине проникновения. В воздухе шина расправляется, при отключении физики сохраняет пятно контакта. Смятие ограничено толщиной резины до диска с учётом наклона колеса. При пробитии смещение плоскости контакта уже учитывает уменьшение коллизии.
- Вариант шейдера R4 для поверхностей колёс использует отдельные данные по костям, включая общие меши нескольких колёс. Внешний радиус измеряется по вершинам исходной модели. Смятие учитывает визуальный наклон моста, боковины, освещение, тени и предыдущий кадр.
- `skin.hlsli` и `tire_deformation.hlsli` синхронизированы в `gamedata`, `gamedata_coc`, `gamedata_cs` и `gamedata_soc`. Индекс кости вычисляется беззнаковым делением, предупреждение X3556 устранено.
- Для каждого пакета в памяти проверены 64 варианта HLSL модели и тени. При выключенной деформации байткод совпадает с исходным во всех 32 вариантах каждого пакета. Отдельно проверен расчёт смятия по вершинам всех четырёх колёс ГАЗ-66. После сборки проверить стоянку и пробуждение, движение на 50 Гц, поперечный уклон, вывешивание, повреждение и ремонт, а также два экземпляра машины с разной нагрузкой.

### Этап 324. История и видимость смятия шин в R4

- Подготовка формы шины выполняется один раз за кадр. История для векторов движения обновляется одновременно с матрицами костей. Кадры, в которых видна только тень, не заменяют последнюю форму из основного прохода. При сбросе истории костей предыдущая и текущая формы совпадают.
- Смятие плавно ослабляется в диапазоне от 1,5 до 0,5 пикселя. Для изображения и общих теней используется более крупный масштаб основной камеры и подготовленного прицела. Полное сглаженное смятие сохраняется независимо от камеры.
- В расчётной модели проверены пороги, смена разрешения, приближение, повреждение, порядок проходов, пропуск кадров и сброс истории. После сборки проверить на ГАЗ-66 с TAA или DLSS возврат в кадр после показа одной тени и приближение через оптику к стоящей машине с пробитой шиной.

### Этап 325. Два контакта шины и переключатель R4

- Для каждого колеса сохраняются до двух плоскостей контакта с уровнем. Контакты с близкими нормалями объединяются по глубине. Вертикальная грань бордюра может смять протектор спереди или сзади. Отбор контактов для травы, следов и управления гусеницами остался прежним.
- R4 сопоставляет контакты между кадрами по нормалям, отдельно сглаживает смятие и ослабляет каждое пятно вдали. Шейдер учитывает пересечение плоскостей, ограничивает общее смещение границей диска и сохраняет обе зоны для векторов движения. Если видна только одна зона, расчёт второй пропускается.
- Консольная команда `r4_tire_deformation on/off` включена по умолчанию и действует только на колёса с `tire_deformation = true`.
- В каждом из четырёх пакетов проверены в памяти 64 варианта HLSL для модели и тени. Для 32 вариантов каждого пакета без `USE_TIRE_DEFORMATION` байткод совпал с исходным. На вершинах ГАЗ-66 проверен расчёт смятия на бордюре 15 см, у стены, задним ходом, на пересечении двух пятен и при пробитии.
- После сборки с `IXRAY_UNIT_TEST` и ODE проверить `level_selftest physics_wheel_contact`. В R4 медленно наехать на бордюр прямо и под углом, остановиться до подъёма на него, переключить эффект в консоли и повторить задним ходом. Проверить тень, пробитую шину, переход на ровную дорогу и отсутствие смятия протектора при касании стены боковиной.

### Этап 326. Обычный шейдер при отключении смятия

- R4 сохраняет обычный и деформируемый варианты шейдера для каждой поверхности колёс. Выбор выполняется перед постановкой модели в очередь и сохраняется для всех проходов кадра. При возврате модели в пул восстанавливается исходный материал.
- При `r4_tire_deformation off` пропускаются подготовка формы шины, обновление её истории и передача констант. При повторном включении история начинается заново.
- Для ГАЗ-66 в четырёх пакетах проверены в памяти 32 варианта HLSL модели и тени. Все 16 обычных вариантов совпали с исходным байткодом и не используют буфер смятия.
- После сборки проверить загрузку машины с выключенным эффектом, переключения на месте и в движении, тени и повторное появление машины после удаления. В захвате кадра при выключенном эффекте у колёс должен использоваться обычный вершинный шейдер без `tire_rows`.

### Этап 327. Отключение сбора контактов при выключенном смятии

- В начале кадра R4 обновляет общий атомарный счётчик. При `r4_tire_deformation off` он равен нулю. На любой скорости пропускаются отбор плоскостей шины, вычисление опорных точек и передача этих данных в R4. Обычные контакты физики, следы, трава и управление гусеницами не зависят от переключателя.
- При повторном включении принимаются только новые контакты. У спящей машины колёса остаются круглыми до пробуждения физики, даже если машину не было видно во время переключения. Без переключения сохраняется прежнее пятно контакта спящей машины.
- После сборки проверить выключение на ходу, парковку с выключенным эффектом, повторное включение вне кадра и начало движения. Повторный ввод `on` без отключения не должен сбрасывать форму шины.

### Этап 328. Визуальное смятие машины при столкновении

- В Car Pack параметр `body_deformation_factor` в `[m_car_base]` по умолчанию равен нулю. Значения выше единицы усиливают смятие. Учитывается фактическая потеря здоровья от удара кузовом. Частичный ремонт уменьшает глубину пропорционально доле устранённого повреждения.
- Машина хранит до восьми вмятин в исходных координатах модели. Они записываются в необязательное продолжение данных машины и отдельный блок расширенного сохранения. В старых сохранениях кузов изначально ровный.
- R4 пересчитывает затронутые поверхности при первом показе после изменения формы. Все проходы используют одни и те же вершины. Исходная геометрия модели, физические контакты и проверка попаданий остаются прежними.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. В игре сравнить две одинаковые машины при ударе одной из них, проверить удар в угол и в дверь, тени, повторную загрузку, частичный и полный ремонт. Убедиться, что после удаления машины новый экземпляр модели не получает её повреждения.

### Этап 329. Защита колёс и настройка формы вмятин

- Кости колёс и их потомки исключены из смятия кузова независимо от настройки шин. На общих мешах проверяются веса отдельных вершин. Целиком колёсные меши используют исходную геометрию.
- В `vehicles.ltx` добавлены предел итогового смещения в метрах `body_deformation_max_offset`, выраженность складок `body_deformation_randomness` и множитель радиуса `body_deformation_radius_factor`. Формат сохранений прежний. При загрузке применяются текущие настройки.
- Для проверки ударить крылом о препятствие, проехать с вывернутыми колёсами, загрузить сохранение и снова проверить вращение. Для общего меша подходят Golf и ЛуАЗ. Проверить перекрывающиеся вмятины, радиусы `0.5` и `2`, сохранение складок и частичный ремонт.

### Этап 330. Смещение руля и рычага КПП при смятии кабины

- R4 вычисляет смещение в исходной точке вращения каждой кости руля (`steer`) и рычага КПП (`gear`). Дочерние кости наследуют перенос один раз. Вершины сохраняют исходные веса, в том числе у основания рычага.
- Поворот руля, переключение передач и IK рук используют смещённые точки. Ремонт возвращает их вместе с кузовом. Новых параметров и данных в сохранениях нет.
- На ГАЗ-66 проверить удар в кабину со стороны водителя, поворот руля до упора в обе стороны и переключение передач от первого лица. Проверить хват рук, основание рычага, повторную загрузку и частичный и полный ремонт. При ударе за пределами кабины точки вращения должны остаться на месте, если вмятина до них не доходит.

### Этап 331. Индивидуальные складки, кромка вмятины и боковое смещение

- Новые вмятины получают собственные направления, частоты и фазы волн. При объединении ударов сохраняется исходное зерно рисунка. DNT2 и `CCar::body_dents_v2` добавляют по 4 байта на вмятину. При чтении DNT1 и `CCar::body_dents` остаётся прежний рисунок.
- Диапазон `body_deformation_randomness` расширен до 4. Выпирание кромки и боковое смещение задаются долями глубины от 0 до 0,5 через `body_deformation_bulge` и `body_deformation_spread`. По умолчанию оба эффекта выключены. Ограничение глубины учитывает крутизну складок и смещение металла. R4 пересчитывает нормали по изменённой форме.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. Проверить старое сохранение, похожие удары на двух машинах, частичный ремонт, повторную загрузку и восстановление формы при полном ремонте. Сравнить значения 0 и максимальные, в том числе на узких вмятинах при боковом ударе и на стыках мешей.

### Этап 332. Вытянутая вмятина от нескольких контактов

- В течение `collision_hit_cooldown` машина запоминает до восьми дополнительных точек кузова в исходных координатах модели. Событие урона остаётся одно. При отсутствии потери здоровья повреждение не создаётся.
- Одна капсула проходит через исходную точку удара. Длина и глубина с каждой стороны зависят от положения и силы контактов. Повторные касания в одном месте не складываются. После завершения интервала уточняется форма. Сохранение учитывает уже собранные точки.
- DNT3 и `CCar::body_dents_v3` сохраняют ось, расстояния и относительную глубину на концах. DNT1 и DNT2 загружаются с нулевой длиной капсулы.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. На ГАЗ-66 сравнить удары о столб и широкую стену при частоте физики 50 и 100 Гц. Проверить последовательный контакт бампера и кабины, скользящий удар, одиночный урон за интервал, сохранение, частичный и полный ремонт. Проверить прежние сохранения.

### Этап 333. Скорость в точке удара и длина вмятины

- В ODE визуальное смятие использует относительную скорость точек с учётом вращения обеих сторон. В Box3D используется скорость сближения до решения контакта, при её отсутствии запрашивается скорость в точке. Формула урона и его таймер сохранены. Вращательный удар, прошедший порог только по скорости точки, может оставить вмятину без потери здоровья. Она сохраняется и устраняется ремонтом.
- Сильнейшая точка в интервале задаёт центр и глубину. Предыдущие контакты пересчитываются относительно неё без суммирования энергии. Вместо 3,5 м используются размеры модели по трём осям с допуском 10 см. Для длинных капсул сохранён формат DNT3.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. Проверить падение ПАЗа плашмя и с переворотом, противоположные углы крыши, ремонт и загрузку вмятины при полном здоровье. Сравнить урон при прямом столкновении и при выключенном смятии, проверить одиночный удар при нулевом интервале.

### Этап 334. Горизонтальное смещение колёс при смятии

- R4 берёт смещение в центре цилиндра колеса при изменении вмятин. При отрисовке колесо и дочерние детали смещаются целиком после расчёта развала. Высота в мировых координатах сохраняется даже при крене. Физика, выбор объектов лучом и катки активных гусениц используют исходную позу.
- Пока смещение отсутствует, отдельная поза колёс не нужна. Неизменившееся поле вмятин не требует блокировок при чтении. Слишком слабые дополнительные контакты отбрасываются до поиска физического элемента.
- После сборки проверить `level_selftest vehicle_body_dents`, боковой удар у ступицы ПАЗа и ГАЗ-66, вращение на вывернутых колёсах, крен, контакт шины с дорогой, тени, сохранение, частичный и полный ремонт. Проверить совпадение катков и ленты ДТ-75.

### Этап 335. Диапазон выпирания кромки и бокового смещения

- Верхний предел `body_deformation_bulge` и `body_deformation_spread` увеличен с 0,5 до 2. Сохраняются автоматическое ограничение глубины и `body_deformation_max_offset`. Для проверки запустить `level_selftest vehicle_body_dents` и сравнить по отдельности значения 0, 0,5 и 2 при одинаковом ударе.

### Этап 336. Повреждение и смещение автомобильного света

- При смятии кузова R4 смещает источник света и `glow` на величину деформации в центре лампы. Направление луча сохраняется. Порог `body_deformation_light_limit` задаётся в метрах для машины или отдельной лампы. В Car Pack он равен 0,08 м. Ноль отключает поломку.
- Фара, её подсветка и свечение гаснут вместе. Одинаковая кость не связывает удалённые габариты с передней фарой. Для стандартных светящихся материалов скрываются треугольники ближайшей сломанной лампы. На костях направленных источников и корневой кости зона ограничена 35 см для защиты подсветки приборов. У ЗАЗ обе задние накладки могут быть привязаны к левой кости. Дальняя накладка гаснет вместе с ближайшей лампой той же группы в пределах 15 см.
- Положение переключателя сохраняется. После ремонта и загрузки состояние определяется по текущим вмятинам. Формат сохранений прежний.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. На двух одинаковых машинах проверить удар в одну фару, повторное включение, приборы, сохранение и частичный ремонт. На БТР проверить габарит и фару на общей кости, на ПАЗе плафоны салона. Проверить стоп-сигналы, задний ход, свет при работающем двигателе и переопределение порога нулём.

### Этап 337. Звук поломки автомобильной лампы

- В `[veh_base_car_sound]` файла `veh_base.ltx` оставлен закомментированный пример `light_break_sound`. При смятии звук раздаётся в точке новой поломки независимо от выключателя. При нескольких новых поломках за один пересчёт выбирается самая сильно смещённая лампа.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. Проверить отсутствие звука без настройки, назначить существующий звук, разбить одну и обе фары, повторить удар по разбитой фаре. Проверить выключенный свет, сохранение, загрузку, ремонт и повторную поломку.

### Этап 338. Разбитие автомобильных стёкол при смятии

- R4 при статическом и динамическом освещении разделяет поверхности `models\window` на связные группы, включая стёкла приборов и фар. Участки с одинаковой костью и совпадающими в пределах 12 мм границами считаются сторонами одного стекла. Подготовленные группы общие для копий модели. Видимость и повреждения индивидуальны.
- Порог `body_deformation_glass_limit` в Car Pack равен 0,04 м. Проверяются только изменения вмятин. Состояние восстанавливается по вмятинам, формат сохранения и физические коллизии не изменились.
- При одновременном разбитии нескольких стёкол используется один звук из библиотеки материалов. Назначенный звук поломки лампы имеет приоритет при совместном разрушении. Общая пауза между звуками составляет 0,15 с на машину.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. Проверить ГАЗ-66 и ПАЗ в обоих режимах освещения R4. Ударить одну из двух одинаковых машин, осмотреть окно с обеих сторон и на расстоянии, проверить соседние окна, фары, приборы и капли дождя. Проверить одновременную поломку лампы и стекла с `light_break_sound` и без него, повторный удар, тихую загрузку и восстановление после ремонта. При нулевом пороге стёкла должны оставаться видимыми.

### Этап 339. Смещение петель при смятии дверей

- При изменении вмятин R4 определяет смещение кузова в точке каждой петли. При повороте створки компенсируется разница между поворотом этого смещения вместе с креплением и вместе с самой створкой. Закрытая дверь сохраняет форму вмятины. При ремонте смещение уменьшается вместе с ней.
- Поправка охватывает двери, багажник, створки с приводом, их дочерние детали, положение света, свечения и звуков разбития. Составные двери учитывают движение родительской створки. Физические шарниры, коллизии, выбор двери и формат сохранения не меняются.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. На УАЗе смять стойку у петли, проверить поворот до упора, обратное закрытие и загрузку с приоткрытой дверью. На ГАЗ-66 проверить движение двери вместе с кабиной и откидной борт. На ПАЗе проверить обе половины складных дверей. Повторить после частичного и полного ремонта.

### Этап 340. Радиус отключения подсветки фары

- `body_deformation_light_radius` в секции машины задаёт радиус в метрах для направленных фар и корневой кости. По умолчанию он равен 0,35 м. В Car Pack для теста задано 0,55 м. Индивидуальная настройка в секции источника модели имеет приоритет. Радиус действует на светящиеся треугольники той же кости. Группировка близких источников и отдельное правило задних фонарей сохранены.
- После сборки с `IXRAY_UNIT_TEST` выполнить `level_selftest vehicle_body_dents`. На КамАЗе проверить нижние габариты после поломки левой и правой фар по очереди. Приборы и верхние габариты должны оставаться включёнными. Сравнить значения 0,35 и 0,55 м на одной фаре. Проверить БТР, ME 412 и Murciélago, затем ремонт и повторную загрузку.

### Этап 341. Контакты на краях плит и ограничение выталкивания ODE

- Для коррекции боксов и колёс о геометрию уровня принят постоянный предел 4 м/с. Для диагностики разделены `ph_correction_limit` и `ph_recovery_friction`. Уточнены выбор нормали, проверка внутренних швов и опора на два конца ребра.
- В `physics_flat_contacts` проверяются край с перекрытием 2 мм при глубине плоскости 9 см, перестановки вершин и обе очередности граней шва. После сборки проверить на 100/150/200 Гц: переезд стыков материалов, бордюр под углом, скольжение днищем, пробитую шину, посадку после прыжка, ДТ-75 на рельсах и обычный ящик на краю. Сравнить `bias_mps`, `erp_in`, `erp`, `mu` при раздельном переключении двух параметров.

### Этап 342. Стабилизация опоры боксов на рёбрах

- Плавный порог смены нормали, допуск по размеру и проникновению бокса, отдельная глубина концов опоры. В диагностику добавлены изменение нормали и числа контактов, скорость сближения, срабатывание ограничения ERP и нехватка бюджета проверки шва.
- Расширен `physics_flat_contacts`. После сборки проверить также проезд вдоль бордюра и по рельсам, касание днищем и предмет между катками. Сопоставить смену нормали и числа контактов с рывками кузова на 100/150/200 Гц.

### Этап 343. Общие правила контактов физических тел ODE

- Убраны автомобильные признаки для выбора опоры бокса и ограничения коррекции. Для боксов, сфер и цилиндров действуют общие правила трения при выталкивании и предела 4 м/с. Для контактов двух тел добавлен `ph_dynamic_contact_fixes`.
- После сборки сравнить оба режима на штабеле ящиков, при столкновении машин, наезде на бочку и зажатии предмета между катками. Отдельно проверить проход персонажа рядом с машиной и самоколлизии.

### Этап 344. Единый переключатель исправлений контактов ODE

- `ph_collision_fixes 0/1` заменяет раздельные переключатели этапов 341–343, трения скольжения и восстановления из проникновения. По умолчанию исправления включены. Для сравнения повторить один и тот же сценарий в обоих режимах с включённым `rs_car_collision_debug`.

### Диагностика зацепов составного кузова

- Добавлены файловая запись `rs_car_collision_debug 3`, импульсы отдельных контактов обоих решателей ODE, сопоставление тел и встречных нормалей, проверка скрытой поверхности бокса. Кандидаты остаются в решателе.
- После пересборки повторить зацеп кузова и бампера на 50 Гц. Проверить непрерывность шагов, `solved`, импульсы пары, `lever_m`, `body_id` и `cover_m` до остановки и при освобождении. Сопоставить с обычным проездом и ударом об открытую стену.

### Ближняя привязка колеса

- Добавлена проверка зазора ориентированного цилиндра после 1,5 с отсутствия прогресса. Сравнить с `18.04.16` на 50 Гц: зацеп переднего левого колеса на 65–75 см, `near_tether`, `tether_check`, `exit_gap_m`, `other_body_stall`, переход к обычным контактам. Проверить также удержание у стены, на бордюре и на грунте.

### Удалённая привязка колеса после выхода из дерева

- Добавлена локальная перепроверка выхода за узкое препятствие при длительной привязке. Проверить на 50 Гц с `rs_car_collision_debug 3`: переднее левое и заднее правое колёса, затем тонкая стена, протяжённая стена, земля и обычная езда. Сравнить с записью `17.43.49`, проверить `tether_check`, `release-tether`, повторные привязки и импульсы после выхода.

### Диагностика остановки аварийного восстановления

- В режиме 3 добавлены причины удержания треугольника, расстояние до цели возврата, наблюдение за прогрессом, состоянием тел и ручным сбросом. Порог `stall_candidate` служит только для анализа.
- Проверка на 50 Гц: сравнить самостоятельные выходы из дерева с длительным зацепом без коллизий дверей. До сброса подождать 5–10 с, после каждого сброса записать ещё несколько секунд. Сопоставить `recovery_reason`, `same_body_opp`, `sleep`, `wake`, `reset_step` и отсутствие пропусков. Сравнить с обычной стоянкой и ездой, затем проверить на 100/150 Гц.

### Контакты перекрывающихся боксов

- Удалён экспериментальный фильтр скрытых поверхностей. Перекрытие боксов одного тела больше не исключает контакт из решения. Измерение перекрытия для отладочного лога сохранено.
- На 50 Гц повторить зацеп задней оси за дерево и сравнить с обычной опорой на дорогу, стеной и зацепом отдельной двери за опору вышки.

### Проверка заклинивания кузова без ограничения коррекции

- Временно снят предел 4 м/с на контакт. Выбор опоры, трение, фильтрация контактов и ограничение возврата по траектории сохранены.
- Повторить удар ГАЗ-24 о дерево на Юпитере при 50 Гц с `ph_collision_fixes 1` и `rs_car_collision_debug 3`. Сравнить время выхода, скорость машины, `bias_mps` и направления контактов `root` и `dashboard` с записью от 28.12.2026 22:02:41.

### Освобождение динамических боксов при устаревшей траектории

- Добавлена проверка фактического пересечения бокса с сохранённой гранью и отрезка возврата со статической геометрией. Остальные части тела сохраняют свои контакты. В режиме `rs_car_collision_debug 3` успешное освобождение отмечается как `release-box-trajectory`.
- После сборки проверить `physics_flat_contacts`, зацеп задним бампером ГАЗ-24 на Юпитере из записи 28.12.2026 22:24:26 и обычный ящик у дерева, стены и на склоне. Сравнить с `ph_collision_fixes 0` в отдельном проезде.

### Переключение опоры бокса и возврат колеса

- Добавлено переключение опоры для застрявших динамических боксов. Проверка на геометрии «Юпитера» для ГАЗ-24 из записи 22:47:41 выбрала грань 1655949 вместо 1655951. Нужна проверка освобождения в игре.
- Снят отдельный предел глубины возврата `6 × шаг физики` для всех примитивов. В `physics_flat_contacts` добавлена проверка полного расстояния и нормали по положению переднего левого колеса из записи 23:22:28. Сохранены трение и снятие старого контакта после выхода.
- После сборки повторить зацепы колесом и задним мостом, проверку у забора, падение на мягкие колёса и тест ящика на кромке при 50 и 100 Гц. Время физического шага сравнивать с выключенной записью контактов.

### Этап 345. Разворот гусеничной машины на месте

- При `track_drive = true` обе педали и команда поворота задают встречные скорости лент. Предел определяется по первой передаче, `track_turn_factor` и `track_turn_speed_delta`. Отдельных настроек нет.
- Бортовое торможение плавно снимается до начала реверса. Синхронизация катков сохраняется. Обороты учитывают модули скоростей, а момент привода на месте делится поровну между бортами. Помощь повороту ограничена сцеплением, обычные бусты на время манёвра отключены.
- После сборки проверить `level_selftest physics_track_drive` и `level_selftest physics_track_steering`. На ДТ-75 при 50 и 100 Гц проверить обе стороны с места, вход с хода вперёд и назад, смену направления, отпускание каждой клавиши и ручник. Сравнить обычное `W + S` и колёсную машину.

### Этап 346. Переход в разворот и свободный накат

- На ходу разворот подхватывает текущую команду поворота. При удержании обеих педалей на полном приводе и на гусеницах без поворота используется то же поведение, что при отпускании обеих педалей: нейтральный режим привода с обычным осевым сопротивлением и торможением двигателем, штатный расчёт оборотов и коробки. Отдельный свободный накат без сопротивления удалён. Ручник сохраняет приоритет.
- Проверить вход из затяжного поворота на ДТ-75, отпускание руля при удержании обеих педалей, накат на полном приводе и обычный burnout на машине с одной ведущей осью. Сравнить `W + S` с отпущенными педалями на одинаковой скорости и передаче: замедление, обороты, переключения автомата/CVT, ручник, заглушённый двигатель и восстановление после попадания в двигатель. Проверить оба порядка нажатия и отпускание каждой из педалей. Сборка и игровой прогон исправления эквивалентности не выполнялись.

### Второй перехват руля

- Исправлен вылом кисти при полном повороте руля. Ход руля в Car Pack — до ±240° (30° колёс × `stearing_wheel_factor = 8`), а перехват и доворот рассчитаны примерно на 180°: дальше пассивная кисть поворачивалась вместе с ободом без компенсации. Теперь после 195° (`driver_hands_regrip_end + 40°`) она тоже перехватывает руль и возвращается на свою сторону.
- Сборка и игра не запускались. После сборки проверить: упор влево и вправо, быстрый возврат через центр и перекладку из упора в упор, удержание руля около 190–200°, посадку с вывернутыми колёсами, переключение передач на упоре и во время поворота, машину с `driver_hands_gear_left_hand = true` и машину с меньшим ходом руля (ЗАЗ-968 legacy, множитель 3).

### Переход от торможения к встречному ходу гусениц

- Убрана мёртвая зона помощи развороту: при удерживаемых трением лентах она нарастает по целевой скорости обратного хода борта, а не только после снижения скорости корпуса ниже 0,5 м/с. Сохранены предел проскальзывания каждой ленты, проверка тяги, ограничения по сцеплению и моменту. При выключенной `track_turn_assist` поведение не меняется.
- В `physics_track_drive` добавлена проверка перехода для обеих сторон, движения вперёд и назад, частичной команды и трёх пределов скорости разворота: отсутствие мёртвой зоны, монотонность, граница включения и отсутствие помощи без тяги. Сборка, self-test и игра не запускались.
- После сборки проверить на ДТ-75 вход в `W + S + A/D` с хода вперёд и назад: замедление должно переходить в разворот без участка прямолинейного ползания. Повторить с заранее удержанным поворотом, сменой стороны, разными поверхностями, ручником и отрывом борта; сравнить `track_turn_assist` включённую и выключенную.

### Устранение равновесия прямолинейного ползания при входе в разворот

- Предыдущая правка затрагивала только помощь повороту и не устраняла равные противоположные усилия приводов при ещё движущемся корпусе. Ослабление момента внешнего борта теперь плавно зависит от продольной скорости относительно предела разворота, отдельно от давления бортового тормоза. Оно сохраняется после отпускания тормоза и начала реверса внутренней ленты; на месте момент снова делится поровну. Это изменение действует и без `track_turn_assist`.
- В `physics_track_drive` добавлена модель прямолинейного качения: при обеих сторонах поворота, движении вперёд/назад и частичной команде суммарное усилие моторов направлено против продольного движения, а на месте взаимно компенсируется. Это проверка расчёта, не полноценная контактная симуляция. Сборка, self-test и игра не запускались; повторить наблюдавшийся на ДТ-75 переход и проверить отсутствие прямолинейного ползания с помощью повороту и без неё.

### Общие параметры тормозов колёс

- Добавлено чтение `break_torque` и `hand_break_torque` из `[wheels_params]` поверх `[car_definition]`, перед переопределением секцией конкретного колеса. Каждый параметр наследуется независимо; нулевые значения сохраняются. Конфиг ДТ-75 менять не требуется.
- Сборка и игра не запускались. После сборки проверить оба параметра отдельно: отсутствие `[wheels_params]`, отсутствие одного ключа, общее переопределение и ноль в секции колеса; на ДТ-75 сравнить обычный тормоз и ручник. Принудительное бортовое торможение при развороте этим изменением не исправляется.

### Дальнейшие улучшения slide: план

Collision-геометрия, приоритет контактов, stall escape, stall по cside, удержание body-грани и окно stall реализованы в этапах 119–123. Осталось:

- вынести `CarBodyContactAuthorityMs`, пороги slide и параметры stall escape в конфиг машины.

Вне плана:

- обнуление трения car-контакта — трение не является проблемой;
- привязка состояния slide к `car_id` — машин мало, перенос между машинами практически невозможен;
- оптимизация под много машин — не требуется.

## Оставшиеся работы

- Ручные проверки, отмеченные в этапах: переезд трупа, вода и брызги, камеры/demo_record, кусты, занос/slide, first-person водитель и руки, трава, выход из машины с отсутствующей костью.
- Турели игрока работают: несколько турелей и орудий, наведение, огонь/автоогонь, боезапас, камера и парковка физики; ракетный путь (RPG у Centauro) реализован в коде, но целевого ручного прогона в документе нет. Не реализованы AI-управление турелью; активная турель синхронизируется в MP по этапу 244, но направление ствола, боезапас и fire-состояние не передаются; save/load сохраняет активную турель и вид камеры, но не боезапас турели.
- MP-слой синхронизирует двигатель, свет, владельца, передачу, место, активную турель, здоровье, топливо, двери, колёса и позиции физики; личное оружие сидящих идёт через синхронизацию активного слота актёра; направление ствола и боезапас турели, багажник и занятость не синхронизируются.
- Старые сейвы несовместимы с новым форматом; `CarConfig`/`CarEditor` нерабочие. Нет FMOD-радио, lens flare и AI-вождения.
- Полный ручной чеклист по всем трём базовым машинам и носителям турелей (BRDM, BTR, UAZ, PAZ, Centauro/RPG) не закрыт.
