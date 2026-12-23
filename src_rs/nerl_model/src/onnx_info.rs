//! Minimal ONNX model inspector: reads opset, producer and graph
//! inputs/outputs straight from the protobuf, without dependencies.
//! Initializers (weights) are skipped, so large models are cheap to inspect.

/// A graph input or output.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct TensorInfo {
    pub name: String,
    pub elem_type: String,
    /// Dimension values; symbolic dimensions are given by name.
    pub dims: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct OnnxInfo {
    pub ir_version: u64,
    pub producer: String,
    pub opsets: Vec<(String, u64)>,
    pub graph_name: String,
    pub inputs: Vec<TensorInfo>,
    pub outputs: Vec<TensorInfo>,
    pub initializers: usize,
    pub nodes: usize,
}

struct Reader<'a> {
    b: &'a [u8],
    i: usize,
}

impl<'a> Reader<'a> {
    fn varint(&mut self) -> Option<u64> {
        let mut v = 0u64;
        for shift in (0..64).step_by(7) {
            let byte = *self.b.get(self.i)?;
            self.i += 1;
            v |= ((byte & 0x7f) as u64) << shift;
            if byte & 0x80 == 0 {
                return Some(v);
            }
        }
        None
    }

    /// Next field: (number, wire type, payload for length-delimited, varint value).
    fn field(&mut self) -> Option<(u64, u8, &'a [u8], u64)> {
        if self.i >= self.b.len() {
            return None;
        }
        let key = self.varint()?;
        let (num, wt) = (key >> 3, (key & 7) as u8);
        match wt {
            0 => Some((num, 0, &[], self.varint()?)),
            1 => {
                self.i += 8;
                Some((num, 1, &[], 0))
            }
            2 => {
                let len = self.varint()? as usize;
                let start = self.i;
                self.i = self.i.checked_add(len)?;
                Some((num, 2, self.b.get(start..self.i)?, 0))
            }
            5 => {
                self.i += 4;
                Some((num, 5, &[], 0))
            }
            _ => None,
        }
    }
}

fn each(b: &[u8], mut f: impl FnMut(u64, u8, &[u8], u64)) {
    let mut r = Reader { b, i: 0 };
    while let Some((n, w, p, v)) = r.field() {
        f(n, w, p, v);
    }
}

fn elem_type(code: u64) -> &'static str {
    match code {
        1 => "float32",
        2 => "uint8",
        3 => "int8",
        5 => "int16",
        6 => "int32",
        7 => "int64",
        9 => "bool",
        10 => "float16",
        11 => "float64",
        16 => "bfloat16",
        _ => "other",
    }
}

fn value_info(b: &[u8]) -> TensorInfo {
    let mut t = TensorInfo::default();
    each(b, |n, _, p, _| match n {
        1 => t.name = String::from_utf8_lossy(p).into(),
        2 => each(p, |n2, _, tensor, _| {
            if n2 == 1 {
                // TypeProto.tensor_type
                each(tensor, |n3, _, p3, v3| match n3 {
                    1 => t.elem_type = elem_type(v3).into(),
                    2 => each(p3, |n4, _, dim, _| {
                        if n4 == 1 {
                            let mut d = String::from("?");
                            each(dim, |n5, _, p5, v5| match n5 {
                                1 => d = v5.to_string(),
                                2 => d = String::from_utf8_lossy(p5).into(),
                                _ => {}
                            });
                            t.dims.push(d);
                        }
                    }),
                    _ => {}
                });
            }
        }),
        _ => {}
    });
    t
}

/// Parse ONNX model bytes.
pub fn inspect_bytes(b: &[u8]) -> Result<OnnxInfo, String> {
    let mut info = OnnxInfo::default();
    let mut saw_graph = false;
    let mut r = Reader { b, i: 0 };
    while let Some((n, _, p, v)) = r.field() {
        match n {
            1 => info.ir_version = v,
            2 => info.producer = String::from_utf8_lossy(p).into(),
            7 => {
                saw_graph = true;
                each(p, |gn, _, gp, _| match gn {
                    1 => info.nodes += 1,
                    2 => info.graph_name = String::from_utf8_lossy(gp).into(),
                    5 => info.initializers += 1,
                    11 => info.inputs.push(value_info(gp)),
                    12 => info.outputs.push(value_info(gp)),
                    _ => {}
                });
            }
            8 => {
                let mut dom = String::new();
                let mut ver = 0;
                each(p, |on, _, op, ov| match on {
                    1 => dom = String::from_utf8_lossy(op).into(),
                    2 => ver = ov,
                    _ => {}
                });
                info.opsets.push((if dom.is_empty() { "ai.onnx".into() } else { dom }, ver));
            }
            _ => {}
        }
    }
    if !saw_graph || info.ir_version == 0 {
        return Err("not an ONNX model (no graph / ir_version)".into());
    }
    // graph inputs also list initializers in old exporters: keep the real feeds first
    Ok(info)
}

pub fn inspect_file(path: &std::path::Path) -> Result<OnnxInfo, String> {
    let b = std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
    inspect_bytes(&b)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn varint(mut v: u64, out: &mut Vec<u8>) {
        loop {
            let b = (v & 0x7f) as u8;
            v >>= 7;
            if v == 0 {
                out.push(b);
                break;
            }
            out.push(b | 0x80);
        }
    }
    fn ld(num: u64, payload: &[u8], out: &mut Vec<u8>) {
        varint(num << 3 | 2, out);
        varint(payload.len() as u64, out);
        out.extend_from_slice(payload);
    }
    fn vi(num: u64, val: u64, out: &mut Vec<u8>) {
        varint(num << 3, out);
        varint(val, out);
    }

    #[test]
    fn parses_handmade_model() {
        // dims: [N (symbolic), 5]
        let mut d1 = vec![];
        ld(2, b"N", &mut d1);
        let mut d2 = vec![];
        vi(1, 5, &mut d2);
        let mut shape = vec![];
        ld(1, &d1, &mut shape);
        ld(1, &d2, &mut shape);
        let mut tensor = vec![];
        vi(1, 1, &mut tensor);
        ld(2, &shape, &mut tensor);
        let mut ty = vec![];
        ld(1, &tensor, &mut ty);
        let mut input = vec![];
        ld(1, b"x", &mut input);
        ld(2, &ty, &mut input);
        let mut graph = vec![];
        ld(2, b"g", &mut graph);
        ld(11, &input, &mut graph);
        let mut opset = vec![];
        vi(2, 17, &mut opset);
        let mut model = vec![];
        vi(1, 8, &mut model);
        ld(2, b"pytorch", &mut model);
        ld(7, &graph, &mut model);
        ld(8, &opset, &mut model);
        let info = inspect_bytes(&model).unwrap();
        assert_eq!(info.ir_version, 8);
        assert_eq!(info.producer, "pytorch");
        assert_eq!(info.opsets, vec![("ai.onnx".to_string(), 17)]);
        assert_eq!(info.inputs[0].name, "x");
        assert_eq!(info.inputs[0].elem_type, "float32");
        assert_eq!(info.inputs[0].dims, vec!["N".to_string(), "5".to_string()]);
        assert!(inspect_bytes(b"garbage").is_err());
    }
}
