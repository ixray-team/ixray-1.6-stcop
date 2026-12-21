set(IXRAY_FOLDER_TESTS FOLDER "Test")

add_subdirectory("benchmark")
set_target_properties(TestBenchmark PROPERTIES ${IXRAY_FOLDER_TESTS})

add_executable(TestIniSnapshot IniSnapshot.cpp)
target_link_libraries(TestIniSnapshot PRIVATE xrCore)
set_target_properties(TestIniSnapshot PROPERTIES ${IXRAY_FOLDER_TESTS})

add_executable(TestXmlSnapshot XmlSnapshot.cpp)
target_link_libraries(TestXmlSnapshot PRIVATE xrCore)
set_target_properties(TestXmlSnapshot PROPERTIES ${IXRAY_FOLDER_TESTS})
