//! Fast single-pass inspection of the experiment CSV (row/column counts and
//! value range), used to validate source pieces and quantized wire types.

use std::fs::File;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};

/// Summary of a dataset CSV.
#[derive(Clone, Debug, PartialEq)]
pub struct CsvInfo {
    pub path: PathBuf,
    /// Data rows (header excluded).
    pub rows: u64,
    pub columns: usize,
    /// First line contained non-numeric tokens.
    pub has_header: bool,
    pub min: f64,
    pub max: f64,
    /// Every numeric value is a whole number.
    pub all_integer: bool,
    pub size_bytes: u64,
}

impl CsvInfo {
    /// Whether every value fits the integer wire type without loss.
    pub fn fits_integer_type(&self, nerltensor: &str) -> bool {
        let (lo, hi) = match nerltensor {
            "uint8" => (0.0, 255.0),
            "int8" => (-128.0, 127.0),
            "int16" => (-32768.0, 32767.0),
            "int32" => (-2147483648.0, 2147483647.0),
            _ => return true,
        };
        self.all_integer && self.min >= lo && self.max <= hi
    }
}

fn is_number(token: &str) -> bool {
    token.trim().parse::<f64>().is_ok()
}

/// Scan `path` once. Blocking; call from a background thread for big files.
pub fn scan(path: &Path) -> Result<CsvInfo, String> {
    let file = File::open(path).map_err(|e| format!("cannot open {}: {e}", path.display()))?;
    let size_bytes = file.metadata().map(|m| m.len()).unwrap_or(0);
    let mut reader = BufReader::with_capacity(1 << 20, file);
    let mut line = String::new();
    let mut info = CsvInfo {
        path: path.to_path_buf(),
        rows: 0,
        columns: 0,
        has_header: false,
        min: f64::INFINITY,
        max: f64::NEG_INFINITY,
        all_integer: true,
        size_bytes,
    };
    let mut first = true;
    loop {
        line.clear();
        let n = reader
            .read_line(&mut line)
            .map_err(|e| format!("read error in {}: {e}", path.display()))?;
        if n == 0 {
            break;
        }
        let trimmed = line.trim_end_matches(['\n', '\r']);
        if trimmed.trim().is_empty() {
            continue;
        }
        if first {
            first = false;
            info.columns = trimmed.split(',').count();
            if trimmed.split(',').any(|t| !is_number(t)) {
                info.has_header = true;
                continue;
            }
        }
        info.rows += 1;
        for token in trimmed.split(',') {
            if let Ok(v) = token.trim().parse::<f64>() {
                info.min = info.min.min(v);
                info.max = info.max.max(v);
                if v.fract() != 0.0 {
                    info.all_integer = false;
                }
            }
        }
    }
    if info.rows == 0 {
        info.min = 0.0;
        info.max = 0.0;
    }
    Ok(info)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scans_header_rows_and_range() {
        let tmp = tempfile::tempdir().unwrap();
        let p = tmp.path().join("d.csv");
        std::fs::write(&p, "a,b,label\n1,2,0\n3,255,1\n\n").unwrap();
        let info = scan(&p).unwrap();
        assert!(info.has_header);
        assert_eq!((info.rows, info.columns), (2, 3));
        assert_eq!((info.min, info.max), (0.0, 255.0));
        assert!(info.fits_integer_type("uint8"));
        assert!(!info.fits_integer_type("int8"));
        assert!(info.fits_integer_type("float16"));
    }

    #[test]
    fn detects_fractional_values_without_header() {
        let tmp = tempfile::tempdir().unwrap();
        let p = tmp.path().join("d.csv");
        std::fs::write(&p, "0.5,1\n2,3\n").unwrap();
        let info = scan(&p).unwrap();
        assert!(!info.has_header);
        assert_eq!(info.rows, 2);
        assert!(!info.all_integer);
        assert!(!info.fits_integer_type("uint8"));
    }
}
