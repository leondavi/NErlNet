#****************************************************
# Authors: David Leon
# 29/10/2021
# 
# @copyright Copyright (c) 2021 Nerlnet
# *****************************************************/ 

project(src_cpp)

add_subdirectory(common)
add_subdirectory(nerltensor)   # backend independent NerlTensor codec + nerlTensorNIF
add_subdirectory(source)

if(NERLWOLF)
    message("[NERLNET] Wolfram Engine nif extension is enabled")
    add_subdirectory(wolframBridge)
endif()

if(NERLTORCH)
    message("[NERLNET] Libtorch nif extension is enabled")
    add_subdirectory(torchBridge)
endif()

if(NERLONNX)
    message("[NERLNET] ONNX Runtime nif extension is enabled")
    add_subdirectory(onnxBridge)
endif()
