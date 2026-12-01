cmake_minimum_required(VERSION 3.16)
project(dominoes_bot LANGUAGES CXX)

if(EMSCRIPTEN)
    add_compile_options(-fexceptions)
else()
    find_package(Threads REQUIRED)
endif()

add_library(dominoes_engine src/board.cpp src/domino.cpp src/game.cpp)
target_include_directories(dominoes_engine PUBLIC include)
target_compile_features(dominoes_engine PUBLIC cxx_std_20)
set_target_properties(dominoes_engine PROPERTIES CXX_EXTENSIONS OFF)

if(MSVC)
    target_compile_options(dominoes_engine PRIVATE /W4)
else()
    target_compile_options(dominoes_engine PRIVATE -Wall -Wextra -Wpedantic)
endif()

add_library(dominoes_greedy src/greedy.cpp)
target_link_libraries(dominoes_greedy PUBLIC dominoes_engine)
add_library(dominoes_search src/search.cpp src/hand_candidates.cpp src/decision_log.cpp)
target_link_libraries(dominoes_search PUBLIC dominoes_engine)
add_library(dominoes_play src/computer_player.cpp)
target_link_libraries(dominoes_play PUBLIC dominoes_greedy dominoes_search)
set_target_properties(dominoes_play PROPERTIES CXX_EXTENSIONS OFF)
if(EMSCRIPTEN)
    add_executable(dominoes_web src/browser.cpp)
    target_link_libraries(dominoes_web PRIVATE dominoes_play)
    target_link_options(dominoes_web PRIVATE
        -fexceptions --no-entry
        -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web,worker
        -sALLOW_MEMORY_GROWTH=1 -sSTACK_SIZE=524288
        -sEXPORTED_FUNCTIONS=_malloc,_free -sEXPORTED_RUNTIME_METHODS=cwrap,HEAPU8)
    set_target_properties(dominoes_web PROPERTIES OUTPUT_NAME dominoes SUFFIX ".mjs")
    return()
endif()
target_link_libraries(dominoes_search PRIVATE Threads::Threads)
add_executable(dominoes src/terminal.cpp)
set_target_properties(dominoes PROPERTIES OUTPUT_NAME bonefish-dominoes)
target_link_libraries(dominoes PRIVATE dominoes_play)
add_executable(dominoes_match_bot src/match_bot.cpp)
target_link_libraries(dominoes_match_bot PRIVATE dominoes_greedy dominoes_search)
set_target_properties(dominoes_greedy dominoes_search dominoes dominoes_match_bot PROPERTIES CXX_EXTENSIONS OFF)

include(GNUInstallDirs)
set(DOMINOES_MODEL_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../web/public/engine" CACHE PATH
    "Directory containing the three play models and win-probability table")
file(RELATIVE_PATH DOMINOES_INSTALLED_MODEL_DIR
    "${CMAKE_INSTALL_FULL_BINDIR}" "${CMAKE_INSTALL_FULL_DATADIR}/dominoes")
target_compile_definitions(dominoes PRIVATE
    DOMINOES_MODEL_DIR="${DOMINOES_MODEL_DIR}"
    DOMINOES_INSTALLED_MODEL_DIR="${DOMINOES_INSTALLED_MODEL_DIR}")
install(TARGETS dominoes RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}")
foreach(asset IN ITEMS opening.weights specialist.weights late.weights win-probability.txt)
    install(FILES "${DOMINOES_MODEL_DIR}/${asset}"
        DESTINATION "${CMAKE_INSTALL_DATADIR}/dominoes")
endforeach()

string(TOLOWER "${CMAKE_SYSTEM_NAME}" package_platform)
set(CPACK_GENERATOR TGZ)
set(CPACK_PACKAGE_NAME bonefish-dominoes)
set(CPACK_PACKAGE_FILE_NAME "bonefish-dominoes-${package_platform}-${CMAKE_SYSTEM_PROCESSOR}")
include(CPack)

include(CTest)
if(BUILD_TESTING)
    add_executable(domino_tests tests/domino_tests.cpp)
    target_link_libraries(domino_tests PRIVATE dominoes_engine)
    set_target_properties(domino_tests PROPERTIES CXX_EXTENSIONS OFF)
    add_test(NAME domino_tests COMMAND domino_tests)
    add_executable(board_tests tests/board_tests.cpp)
    target_link_libraries(board_tests PRIVATE dominoes_engine)
    set_target_properties(board_tests PROPERTIES CXX_EXTENSIONS OFF)
    add_test(NAME board_tests COMMAND board_tests)
    add_executable(game_tests tests/game_tests.cpp)
    target_link_libraries(game_tests PRIVATE dominoes_engine)
    set_target_properties(game_tests PROPERTIES CXX_EXTENSIONS OFF)
    add_test(NAME game_tests COMMAND game_tests)
    add_executable(scala_replay_tests tests/scala_replay_tests.cpp)
    target_link_libraries(scala_replay_tests PRIVATE dominoes_engine)
    set_target_properties(scala_replay_tests PROPERTIES CXX_EXTENSIONS OFF)
    add_test(NAME scala_replay_tests
        COMMAND scala_replay_tests "${CMAKE_CURRENT_SOURCE_DIR}/tests/scala_replay.txt")
    add_executable(search_tests tests/search_tests.cpp)
    target_link_libraries(search_tests PRIVATE dominoes_search)
    set_target_properties(search_tests PROPERTIES CXX_EXTENSIONS OFF)
    add_test(NAME search_tests
        COMMAND search_tests "${CMAKE_CURRENT_SOURCE_DIR}/tests/fixed_search.txt")
endif()
