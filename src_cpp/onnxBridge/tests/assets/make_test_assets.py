#!/usr/bin/env python3
# ****************************************************
# Authors: David Leon
#
# Generates the tiny ONNX models and numpy reference outputs used by the
# native onnx_bridge_tests and by onnxTests.erl.
#
# The generated files are committed, so building/running the tests needs no
# Python. Re-generate only when the test models change:
#
#   python3 -m venv /tmp/onnxvenv && /tmp/onnxvenv/bin/pip install numpy onnx onnxruntime
#   /tmp/onnxvenv/bin/python src_cpp/onnxBridge/tests/assets/make_test_assets.py
#
# Models (opset 17, IR 8 so any ONNX Runtime >= 1.15 loads them):
#   mlp_5_8_3.onnx        input[batch,5] -> Gemm(8) -> Relu -> Gemm(3) -> Softmax -> probs[batch,3]
#   mlp_5_8_3_b1.onnx     same weights, batch dim fixed to 1 (exercises batch chunking)
#   mlp_5_8_3_fp16in.onnx same weights, float16 input (Cast to float inside the graph)
#   conv_small.onnx       input[batch,1,6,6] -> Conv(2,3x3,pad1) -> Relu -> Flatten -> Gemm(4) -> logits[batch,4]
#   mlp_5_8_3_ext.onnx    mlp_5_8_3 with its weights in the external data file mlp_5_8_3_ext.onnx.data
#
# Reference files (<model>.ref.txt, plain text so C++ and Erlang parse them easily):
#   input_shape  d0 d1 ...
#   input        v v v ...        (float32 values, row major)
#   output_shape d0 d1 ...
#   output       v v v ...        (numpy reference, float64 math)
# *****************************************************
import os

import numpy as np
import onnx
from onnx import TensorProto, helper, numpy_helper

HERE = os.path.dirname(os.path.abspath(__file__))
OPSET = 17
IR_VERSION = 8


def save(model, name):
    onnx.checker.check_model(model)
    path = os.path.join(HERE, name)
    onnx.save(model, path)
    print("wrote", path)


def write_ref(name, x, y):
    path = os.path.join(HERE, name)
    with open(path, "w", encoding="ascii") as f:
        f.write("input_shape " + " ".join(str(d) for d in x.shape) + "\n")
        f.write("input " + " ".join(repr(float(v)) for v in x.astype(np.float32).ravel()) + "\n")
        f.write("output_shape " + " ".join(str(d) for d in y.shape) + "\n")
        f.write("output " + " ".join(repr(float(v)) for v in y.ravel()) + "\n")
    print("wrote", path)


def softmax(z):
    z = z - z.max(axis=1, keepdims=True)
    e = np.exp(z)
    return e / e.sum(axis=1, keepdims=True)


def mlp_graph(batch_dim, input_type):
    rng = np.random.default_rng(7)
    w1 = rng.normal(0, 0.5, size=(8, 5)).astype(np.float32)
    b1 = rng.normal(0, 0.1, size=(8,)).astype(np.float32)
    w2 = rng.normal(0, 0.5, size=(3, 8)).astype(np.float32)
    b2 = rng.normal(0, 0.1, size=(3,)).astype(np.float32)
    inits = [numpy_helper.from_array(w1, "fc1.weight"), numpy_helper.from_array(b1, "fc1.bias"),
             numpy_helper.from_array(w2, "fc2.weight"), numpy_helper.from_array(b2, "fc2.bias")]
    nodes = []
    first = "input"
    if input_type == TensorProto.FLOAT16:
        nodes.append(helper.make_node("Cast", ["input"], ["input_f32"], to=TensorProto.FLOAT))
        first = "input_f32"
    nodes += [
        helper.make_node("Gemm", [first, "fc1.weight", "fc1.bias"], ["h1"], transB=1),
        helper.make_node("Relu", ["h1"], ["a1"]),
        helper.make_node("Gemm", ["a1", "fc2.weight", "fc2.bias"], ["logits"], transB=1),
        helper.make_node("Softmax", ["logits"], ["probs"], axis=1),
    ]
    graph = helper.make_graph(
        nodes, "nerlnet_mlp_5_8_3",
        [helper.make_tensor_value_info("input", input_type, [batch_dim, 5])],
        [helper.make_tensor_value_info("probs", TensorProto.FLOAT, [batch_dim, 3])],
        inits)
    model = helper.make_model(graph, opset_imports=[helper.make_opsetid("", OPSET)], producer_name="nerlnet-tests")
    model.ir_version = IR_VERSION

    def reference(x):
        h = np.maximum(x.astype(np.float64) @ w1.T.astype(np.float64) + b1, 0.0)
        return softmax(h @ w2.T.astype(np.float64) + b2)

    return model, reference


def conv_graph():
    rng = np.random.default_rng(11)
    wc = rng.normal(0, 0.4, size=(2, 1, 3, 3)).astype(np.float32)
    bc = rng.normal(0, 0.1, size=(2,)).astype(np.float32)
    wf = rng.normal(0, 0.2, size=(4, 72)).astype(np.float32)
    bf = rng.normal(0, 0.1, size=(4,)).astype(np.float32)
    inits = [numpy_helper.from_array(wc, "conv.weight"), numpy_helper.from_array(bc, "conv.bias"),
             numpy_helper.from_array(wf, "fc.weight"), numpy_helper.from_array(bf, "fc.bias")]
    nodes = [
        helper.make_node("Conv", ["image", "conv.weight", "conv.bias"], ["c"], kernel_shape=[3, 3], pads=[1, 1, 1, 1]),
        helper.make_node("Relu", ["c"], ["r"]),
        helper.make_node("Flatten", ["r"], ["f"], axis=1),
        helper.make_node("Gemm", ["f", "fc.weight", "fc.bias"], ["logits"], transB=1),
    ]
    graph = helper.make_graph(
        nodes, "nerlnet_conv_small",
        [helper.make_tensor_value_info("image", TensorProto.FLOAT, ["N", 1, 6, 6])],
        [helper.make_tensor_value_info("logits", TensorProto.FLOAT, ["N", 4])],
        inits)
    model = helper.make_model(graph, opset_imports=[helper.make_opsetid("", OPSET)], producer_name="nerlnet-tests")
    model.ir_version = IR_VERSION

    def reference(x):
        n = x.shape[0]
        xp = np.pad(x.astype(np.float64), ((0, 0), (0, 0), (1, 1), (1, 1)))
        out = np.zeros((n, 2, 6, 6))
        for o in range(2):
            for i in range(6):
                for j in range(6):
                    out[:, o, i, j] = (xp[:, 0, i:i + 3, j:j + 3] * wc[o, 0]).sum(axis=(1, 2)) + bc[o]
        out = np.maximum(out, 0.0).reshape(n, 72)
        return out @ wf.T.astype(np.float64) + bf

    return model, reference


def main():
    rng = np.random.default_rng(3)

    mlp, mlp_ref = mlp_graph("batch", TensorProto.FLOAT)
    save(mlp, "mlp_5_8_3.onnx")
    x = rng.normal(0, 1, size=(4, 5)).astype(np.float32)
    write_ref("mlp_5_8_3.ref.txt", x, mlp_ref(x))

    mlp_b1, _ = mlp_graph(1, TensorProto.FLOAT)
    save(mlp_b1, "mlp_5_8_3_b1.onnx")

    mlp_ext, _ = mlp_graph("batch", TensorProto.FLOAT)
    onnx.checker.check_model(mlp_ext)
    onnx.save(mlp_ext, os.path.join(HERE, "mlp_5_8_3_ext.onnx"), save_as_external_data=True, all_tensors_to_one_file=True,
              location="mlp_5_8_3_ext.onnx.data", size_threshold=0)
    print("wrote", os.path.join(HERE, "mlp_5_8_3_ext.onnx"))

    mlp16, _ = mlp_graph("batch", TensorProto.FLOAT16)
    save(mlp16, "mlp_5_8_3_fp16in.onnx")

    conv, conv_ref = conv_graph()
    save(conv, "conv_small.onnx")
    xc = rng.normal(0, 1, size=(3, 1, 6, 6)).astype(np.float32)
    write_ref("conv_small.ref.txt", xc, conv_ref(xc))

    # Cross-check the numpy references against onnxruntime when it is installed.
    try:
        import onnxruntime as ort
    except ImportError:
        return
    for name, inp, ref in (("mlp_5_8_3.onnx", x, mlp_ref(x)), ("conv_small.onnx", xc, conv_ref(xc))):
        sess = ort.InferenceSession(os.path.join(HERE, name), providers=["CPUExecutionProvider"])
        got = sess.run(None, {sess.get_inputs()[0].name: inp})[0]
        err = float(np.abs(got - ref).max())
        print(f"{name}: onnxruntime vs numpy max abs err {err:.2e}")
        assert err < 1e-5, name


if __name__ == "__main__":
    main()
