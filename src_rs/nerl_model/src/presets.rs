//! Ready-made worker templates for OpenNN and libtorch.

use crate::worker::Worker;
use serde_json::{json, Value};

pub struct Preset {
    pub name: &'static str,
    pub description: &'static str,
    /// `false` = legacy OpenNN template (kept for conversion and reference).
    pub torch: bool,
    pub build: fn() -> Worker,
}

fn onn(model: &str, sizes: &str, types: &str, funcs: &str, loss: &str, lr: &str) -> Worker {
    Worker {
        model_type: model.into(),
        layers_sizes: sizes.into(),
        layer_types: types.into(),
        layers_functions: funcs.into(),
        loss_method: loss.into(),
        lr: lr.into(),
        ..Worker::new_default()
    }
}

fn torch(spec: &str, loss: &str, input: Value, labels: Value) -> Worker {
    let mut w = Worker::new_torch_default();
    w.torch_model_spec = spec.into();
    w.train_params.insert("loss".into(), Value::from(loss));
    w.train_params.insert("input_tensor_shape".into(), input);
    w.train_params.insert("labels_shape".into(), labels);
    w
}

pub const PRESETS: &[Preset] = &[
    Preset {
        name: "MLP classifier (synthetic)",
        description: "5 features → 3 classes, the Nerlnet synthetic 3-gaussians example",
        torch: false,
        build: || onn("2", "5,16,8,3", "1,3,3,5", "1,6,6,4", "6", "0.001"),
    },
    Preset {
        name: "MNIST MLP",
        description: "784 → 128 → 64 → 10 softmax",
        torch: false,
        build: || onn("2", "784,128,64,10", "1,3,3,5", "1,6,6,4", "6", "0.001"),
    },
    Preset {
        name: "LeNet-style CNN (MNIST)",
        description: "Conv → Pool → Conv → Flatten → Dense → Softmax (as in the repository vision examples)",
        torch: false,
        build: || {
            onn("4", "28x28x1k5x5x1x6p0s1t1,28x28x6k2x2p0s2,14x14x6k4x4x6x12p0s1t0,1,32,10", "2,4,2,9,3,5", "6,2,6,1,6,4", "6", "0.01")
        },
    },
    Preset {
        name: "1-D CNN (EEG)",
        description: "Temporal convolutions for 70-sample signals, 9 classes",
        torch: false,
        build: || {
            onn(
                "2",
                "70x1x1k5x1x1x64p0s1t0,66x1x64k2x1p0s1,65x1x64k5x1x64x64p0s1t0,61x1x64k2x1p0s1,60x1x64k5x1x64x32p0s1t0,1,32,16,9",
                "2,4,2,4,2,9,3,3,3",
                "11,2,11,2,11,1,6,6,11",
                "2",
                "0.00001",
            )
        },
    },
    Preset {
        name: "Transformer text classifier",
        description: "Positional embedding (vocab 1000, 64 tokens, dim 64) → Transformer encoder → mean pooling → softmax (OpenNN 26)",
        torch: false,
        build: || onn("5", "1000x64x64,h4f256,,2", "12,17,15,5", "2,12,3,4", "6", "0.001"),
    },
    Preset {
        name: "LSTM forecaster",
        description: "LSTM over 20 steps × 5 features → 1 value (OpenNN 26)",
        torch: false,
        build: || onn("3", "32i20x5,1", "6,3", "4,5", "2", "0.001"),
    },
    Preset {
        name: "Residual MLP",
        description: "Dense blocks with GELU, batch-norm and a residual Addition",
        torch: false,
        build: || onn("2", "10,64b,64bd10,r1,3", "1,3,3,16,5", "1,12,12,1,4", "6", "0.001"),
    },
    Preset {
        name: "Regression",
        description: "10 → 32 → 16 → 1 linear output, MSE",
        torch: false,
        build: || onn("1", "10,32,16,1", "1,3,3,3", "1,6,6,5", "2", "0.001"),
    },
    Preset {
        name: "Time-series forecaster",
        description: "50-step window → 64 → 32 → 1, tanh",
        torch: false,
        build: || onn("3", "50,64,32,1", "1,3,3,3", "1,4,4,5", "2", "0.001"),
    },
    Preset {
        name: "Autoencoder",
        description: "10 → 32 → 16 → 32 → 10 reconstruction",
        torch: false,
        build: || onn("8", "10,32,16,32,10", "1,3,3,3,3", "1,8,8,8,8", "2", "0.001"),
    },
    Preset {
        name: "AE classifier (anomaly detection)",
        description: "Autoencoder-based classifier with EMA thresholding",
        torch: false,
        build: || {
            let mut w = onn("9", "10,32,16,32,10", "1,3,3,3,3", "1,8,8,8,8", "2", "0.001");
            w.model_args = "k=0.5,alpha=0.4,use_ema_only=1".into();
            w
        },
    },
    Preset {
        name: "Federated client (FedAvg)",
        description: "MLP that syncs with a FedServerAvg sharing token 9922u",
        torch: false,
        build: || {
            let mut w = onn("2", "5,16,8,3", "1,3,3,5", "1,6,6,4", "6", "0.001");
            w.distributed_system_type = "1".into();
            w.distributed_system_token = "9922u".into();
            w.distributed_system_args = "SyncMaxCount=50".into();
            w
        },
    },
    Preset {
        name: "Federated server (FedAvg)",
        description: "Parameter server for clients sharing token 9922u",
        torch: false,
        build: || {
            let mut w = onn("2", "5,16,8,3", "1,3,3,5", "1,6,6,4", "6", "0.001");
            w.distributed_system_type = "2".into();
            w.distributed_system_token = "9922u".into();
            w.distributed_system_args = "SyncMaxCount=50".into();
            w
        },
    },
    Preset {
        name: "Torch · MLP classifier",
        description: "linear → relu → linear → log_softmax, nll loss",
        torch: true,
        build: || {
            torch(
                "linear(in=5,out=32); relu(); dropout(p=0.1); linear(in=32,out=3); log_softmax(dim=1)",
                "nll",
                json!([50, 5]),
                json!([50, 3]),
            )
        },
    },
    Preset {
        name: "Torch · CNN image classifier",
        description: "Two conv blocks with batch-norm for 1×28×28 images",
        torch: true,
        build: || {
            torch(
                "conv2d(in=1,out=16,k=3,padding=1); batchnorm2d(features=16); relu(); maxpool2d(k=2); conv2d(in=16,out=32,k=3,padding=1); relu(); maxpool2d(k=2); flatten(); linear(in=1568,out=128); relu(); dropout(p=0.25); linear(in=128,out=10); log_softmax(dim=1)",
                "nll",
                json!([50, 1, 28, 28]),
                json!([50, 10]),
            )
        },
    },
    Preset {
        name: "Torch · LSTM forecaster",
        description: "LSTM over 20 steps × 5 features → 1 value",
        torch: true,
        build: || {
            torch("lstm(in=5,hidden=64,layers=2,dropout=0.1,out=last); linear(in=64,out=1)", "mse", json!([50, 20, 5]), json!([50, 1]))
        },
    },
    Preset {
        name: "Torch · GRU sequence classifier",
        description: "Bidirectional GRU over 30 steps × 8 features → 4 classes",
        torch: true,
        build: || {
            torch(
                "gru(in=8,hidden=32,bidirectional=1,out=last); linear(in=64,out=4); log_softmax(dim=1)",
                "nll",
                json!([50, 30, 8]),
                json!([50, 4]),
            )
        },
    },
    Preset {
        name: "Torch · Transformer encoder classifier",
        description: "Token embedding + positional encoding + 2 encoder layers + mean pooling",
        torch: true,
        build: || {
            torch(
                "embedding(num=10000,dim=64); positional_encoding(dim=64,max_len=512); transformer_encoder(d_model=64,nhead=4,ff=128,layers=2,dropout=0.1,activation=gelu); seq_pool(mode=mean); linear(in=64,out=2); log_softmax(dim=1)",
                "nll",
                json!([50, 128]),
                json!([50, 2]),
            )
        },
    },
    Preset {
        name: "Torch · Deep CNN (CIFAR-10)",
        description: "Three conv + batch-norm blocks, global average pooling, 3×32×32 → 10 classes",
        torch: true,
        build: || {
            torch(
                "conv2d(in=3,out=32,k=3,padding=1); batchnorm2d(features=32); relu(); conv2d(in=32,out=32,k=3,padding=1); batchnorm2d(features=32); relu(); maxpool2d(k=2); \
                 conv2d(in=32,out=64,k=3,padding=1); batchnorm2d(features=64); relu(); maxpool2d(k=2); \
                 conv2d(in=64,out=128,k=3,padding=1); batchnorm2d(features=128); relu(); adaptive_avgpool2d(out=1); flatten(); dropout(p=0.3); linear(in=128,out=10); log_softmax(dim=1)",
                "nll",
                json!([50, 3, 32, 32]),
                json!([50, 10]),
            )
        },
    },
    Preset {
        name: "Torch · MobileNet-style depthwise CNN",
        description: "Depthwise (groups = channels) + pointwise convolutions with relu6, 3×64×64 → 5 classes",
        torch: true,
        build: || {
            torch(
                "conv2d(in=3,out=16,k=3,stride=2,padding=1); batchnorm2d(features=16); relu6(); \
                 conv2d(in=16,out=16,k=3,padding=1,groups=16); batchnorm2d(features=16); relu6(); conv2d(in=16,out=32,k=1); batchnorm2d(features=32); relu6(); \
                 conv2d(in=32,out=32,k=3,stride=2,padding=1,groups=32); batchnorm2d(features=32); relu6(); conv2d(in=32,out=64,k=1); batchnorm2d(features=64); relu6(); \
                 adaptive_avgpool2d(out=1); flatten(); linear(in=64,out=5); log_softmax(dim=1)",
                "nll",
                json!([50, 3, 64, 64]),
                json!([50, 5]),
            )
        },
    },
    Preset {
        name: "Torch · 1-D CNN time series",
        description: "Conv1d feature extractor over 3 sensor channels × 128 samples → 6 activities",
        torch: true,
        build: || {
            torch(
                "conv1d(in=3,out=32,k=5,padding=2); batchnorm1d(features=32); relu(); maxpool1d(k=2); \
                 conv1d(in=32,out=64,k=5,padding=2); batchnorm1d(features=64); relu(); adaptive_avgpool1d(out=1); flatten(); linear(in=64,out=6); log_softmax(dim=1)",
                "nll",
                json!([50, 3, 128]),
                json!([50, 6]),
            )
        },
    },
    Preset {
        name: "Torch · Sensor transformer",
        description: "Linear projection + positional encoding + transformer encoder over 64 steps × 8 features → 4 classes",
        torch: true,
        build: || {
            torch(
                "linear(in=8,out=64); positional_encoding(dim=64,max_len=64); transformer_encoder(d_model=64,nhead=4,ff=128,layers=2,dropout=0.1,activation=gelu); seq_pool(mode=mean); linear(in=64,out=4); log_softmax(dim=1)",
                "nll",
                json!([50, 64, 8]),
                json!([50, 4]),
            )
        },
    },
    Preset {
        name: "Torch · LSTM sequence autoencoder",
        description: "LSTM encoder/decoder reconstructing 20 steps × 5 features (anomaly detection)",
        torch: true,
        build: || {
            torch(
                "lstm(in=5,hidden=32,out=seq); lstm(in=32,hidden=8,out=seq); lstm(in=8,hidden=32,out=seq); linear(in=32,out=5)",
                "mse",
                json!([50, 20, 5]),
                json!([50, 20, 5]),
            )
        },
    },
    Preset {
        name: "Torch · Autoencoder",
        description: "Symmetric MLP autoencoder with sigmoid output",
        torch: true,
        build: || {
            torch(
                "linear(in=10,out=32); relu(); linear(in=32,out=8); relu(); linear(in=8,out=32); relu(); linear(in=32,out=10); sigmoid()",
                "mse",
                json!([50, 10]),
                json!([50, 10]),
            )
        },
    },
    Preset {
        name: "Torch · Federated client",
        description: "Torch MLP in a FedAvg group (token 9922u)",
        torch: true,
        build: || {
            let mut w =
                torch("linear(in=5,out=16); relu(); linear(in=16,out=3); log_softmax(dim=1)", "nll", json!([50, 5]), json!([50, 3]));
            w.distributed_system_type = "1".into();
            w.distributed_system_token = "9922u".into();
            w
        },
    },
    Preset {
        name: "Torch · Federated server",
        description: "Torch parameter server for token 9922u",
        torch: true,
        build: || {
            let mut w =
                torch("linear(in=5,out=16); relu(); linear(in=16,out=3); log_softmax(dim=1)", "nll", json!([50, 5]), json!([50, 3]));
            w.distributed_system_type = "2".into();
            w.distributed_system_token = "9922u".into();
            w
        },
    },
];

#[cfg(test)]
mod tests {
    use super::*;
    use crate::validate::{validate_worker, Severity};

    #[test]
    fn all_presets_are_valid() {
        for p in PRESETS {
            let w = (p.build)();
            assert_eq!(w.is_torch(), p.torch, "{}", p.name);
            let bad: Vec<_> =
                validate_worker(&w).into_iter().filter(|i| i.severity != Severity::Info && !i.message.contains("legacy OpenNN")).collect();
            assert!(bad.is_empty(), "{}: {bad:?}", p.name);
        }
    }
}
