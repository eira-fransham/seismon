//! Small helpers that don't belong anywhere more specific.

use std::time::Duration;

use byteorder::{LittleEndian, ReadBytesExt};
use futures::AsyncReadExt;
use futures_byteorder::AsyncReadBytes;

#[macro_export]
macro_rules! write_if_neq {
    ($ptr:expr, $value:expr) => {
        let value = $value;

        if $ptr != value {
            $ptr = value;
        }
    };
}

// TODO: handle this unwrap? i64 can handle ~200,000 years in microseconds
#[inline]
pub fn duration_to_f32(d: Duration) -> f32 {
    d.as_micros() as f32 / 1_000_000.0
}

#[inline]
pub fn duration_from_f32(f: f32) -> Duration {
    Duration::from_micros((f * 1_000_000.) as u64)
}

/// Read a `[f32; 3]` in little-endian byte order.
pub fn read_f32_3<R>(reader: &mut R) -> Result<[f32; 3], std::io::Error>
where
    R: ReadBytesExt,
{
    let mut ar = [0.0f32; 3];
    reader.read_f32_into::<LittleEndian>(&mut ar)?;
    Ok(ar)
}

/// Read a `[f32; 3]` in little-endian byte order.
pub async fn read_f32_3_async<R>(
    reader: &mut AsyncReadBytes<'_, R>,
) -> Result<[f32; 3], std::io::Error>
where
    R: AsyncReadExt + Unpin,
{
    Ok([
        reader.read_f32::<futures_byteorder::LittleEndian>().await?,
        reader.read_f32::<futures_byteorder::LittleEndian>().await?,
        reader.read_f32::<futures_byteorder::LittleEndian>().await?,
    ])
}
