# Сборка IX-Ray после обновления из `default`

Выполняйте команды в PowerShell из корня вашего форка IX-Ray. Рабочая ветка — `default-dev`, решение Visual Studio 2026 x64 — `build/IXRay.slnx`. Если команда вернула ошибку, устраните её до следующего шага.

1. **Подготовьте рабочую ветку.** Проверьте `git status --short --branch`. Сохраните незавершённые правки в коммите или stash. Затем переключитесь на ветку форка и получите её опубликованные изменения.

   ```powershell
   git switch default-dev
   git pull --ff-only origin default-dev
   ```

2. **Получите и влейте `default` оригинала.** В этом клоне `origin` указывает на форк. Явный URL работает и без настроенного remote `upstream`. Между `fetch` и `merge` не выполняйте другой `fetch` или `pull` — они перезаписывают `FETCH_HEAD`.

   ```powershell
   git fetch --no-tags https://github.com/ixray-team/ixray-1.6-stcop.git refs/heads/default
   git log --oneline HEAD..FETCH_HEAD
   git merge FETCH_HEAD
   ```

   При конфликтах согласуйте обе стороны, отметьте исправленные файлы через `git add` и завершите `git merge --continue`. Сообщение `Already up to date` означает, что можно переходить к сборке. Если для неё нужны отложенные правки, верните их из stash до запуска CMake.

3. **Обновите существующее решение и зависимости.** CMake использует генератор и параметры из `build/CMakeCache.txt`, восстанавливает NuGet-пакеты и подготавливает остальные SDK. Дождитесь `Generating done`. Обычное обновление сохраняет настройки отладчика в `build/src/xrPlay/xrEngine.vcxproj.user`.

   ```powershell
   cmake -S . -B build
   ```

   Для **первой** конфигурации в пустом `build` используйте `cmake -S . -B build -G "Visual Studio 18 2026" -A x64` (CMake 4.2+, MSVC x64, Windows SDK). Штатный пресет `Engine-x64-Windows` использует VS 2022 и отдельный каталог `build/x64/Engine-Windows`.

   Если NuGet сообщил об ошибке, повторите восстановление напрямую — CMake может продолжить работу после сбоя `restore`. Если NuGet установлен в PATH, используйте `nuget` вместо локального EXE. После успешного восстановления повторите шаг 3.

   ```powershell
   .\build\dep\nuget\nuget.exe restore .\cmake\packages\nuget\Packages.config -SolutionDirectory .\build -ConfigFile .\NuGet.config -NonInteractive
   ```

4. **Соберите решение.** В Visual Studio откройте `build/IXRay.slnx`, выберите `RelWithDebInfo | x64` и нажмите **Сборка → Собрать решение**. Из PowerShell все цели этой конфигурации собирает команда ниже. Для релизной сборки замените `RelWithDebInfo` на `Release`.

   ```powershell
   cmake --build build --config RelWithDebInfo
   ```

5. **Проверьте результат.** Сборка должна завершиться с кодом `0`. В `build/bin/<конфигурация>/` проверьте `xrEngine.exe`, `xrEngineCore.dll`, `xrGame.dll` и `xrRender_R4.dll`, а при включённых R1/R2 — также `xrRender_R1.dll` и `xrRender_R2.dll`. Для запуска из Visual Studio стартовый проект — `xrEngine`, рабочий каталог отладчика — ваша активная установка игры.
