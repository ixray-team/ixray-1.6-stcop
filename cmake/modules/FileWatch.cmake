download_single_header(
    "https://raw.githubusercontent.com/ThomasMonkman/filewatch/refs/heads/master/FileWatch.hpp"
    "fswatcher/filewatch.hpp"
)

set(FileWatchHeader "${EXTERNAL_INCLUDE_DIR}/fswatcher/filewatch.hpp")
file(READ "${FileWatchHeader}" FileWatchSource)
string(REPLACE "FileWatch<StringType>(FileWatch<StringType>&&)" "FileWatch(FileWatch<StringType>&&)" FileWatchSource "${FileWatchSource}")
file(CONFIGURE OUTPUT "${FileWatchHeader}" CONTENT "${FileWatchSource}" @ONLY)
