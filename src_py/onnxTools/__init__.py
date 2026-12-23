"""
Authors: David Leon

onnxTools - helpers for Nerlnet ONNX Runtime workers (src_cpp/onnxBridge):
  inspect_onnx.py                 describe an .onnx model as JSON (NerlDesigner / NerlWorld)
  export_torch_to_onnx.py         PyTorch / layer-spec DSL / TorchScript -> .onnx (+ float16 variant)
  generate_training_artifacts.py  ONNX Runtime training artifacts for on-device training
  onnx_model_reader.py            dependency free .onnx reader
  torch_spec.py                   layer-spec DSL -> torch.nn.Sequential
"""
