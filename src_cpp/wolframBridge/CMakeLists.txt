#****************************************************
# Authors: David Leon
# 16/9/2023
#
# @copyright Copyright (c) 2023 Nerlnet
# *****************************************************/

project(wolframBridge)

add_library(${PROJECT_NAME} OBJECT "start.cpp")
target_link_libraries(${PROJECT_NAME} PUBLIC nerl_nif_base)
