//! Minimal, self-contained Rust FFI bindings to Wolfram's `WolframLibrary.h` (ABI v8).

#![allow(non_camel_case_types, non_snake_case, dead_code)]

use std::ffi::{c_char, c_int, c_void};

pub const WOLFRAM_LIBRARY_VERSION: mint = 8;

pub type mint = i64;
pub type umint = u64;
pub type mbool = c_int;
pub type mreal = f64;
pub type errcode_t = c_int;

pub const MTYPE_INTEGER: mint = 2;
pub const MTYPE_REAL: mint = 3;
pub const MTYPE_COMPLEX: mint = 4;

pub const LIBRARY_NO_ERROR: errcode_t = 0;
pub const LIBRARY_TYPE_ERROR: errcode_t = 1;
pub const LIBRARY_RANK_ERROR: errcode_t = 2;
pub const LIBRARY_DIMENSION_ERROR: errcode_t = 3;
pub const LIBRARY_NUMERICAL_ERROR: errcode_t = 4;
pub const LIBRARY_MEMORY_ERROR: errcode_t = 5;
pub const LIBRARY_FUNCTION_ERROR: errcode_t = 6;
pub const LIBRARY_VERSION_ERROR: errcode_t = 7;

#[repr(C)]
#[derive(Copy, Clone)]
pub struct mcomplex {
    pub ri: [mreal; 2],
}

#[repr(C)]
pub struct st_MNumericArray {
    _private: [u8; 0],
}

pub type MTensor = *mut st_MNumericArray;

#[repr(C)]
#[derive(Copy, Clone)]
pub union MArgument {
    pub boolean: *mut mbool,
    pub integer: *mut mint,
    pub real: *mut mreal,
    pub cmplex: *mut mcomplex,
    pub tensor: *mut MTensor,
    pub sparse: *mut c_void,
    pub numeric: *mut c_void,
    pub image: *mut c_void,
    pub utf8string: *mut *mut c_char,
}

impl MArgument {
    #[inline]
    pub unsafe fn get_integer(self) -> mint {
        *self.integer
    }

    #[inline]
    pub unsafe fn get_real(self) -> mreal {
        *self.real
    }

    #[inline]
    pub unsafe fn get_mtensor(self) -> MTensor {
        *self.tensor
    }

    #[inline]
    pub unsafe fn set_integer(self, value: mint) {
        *self.integer = value;
    }

    #[inline]
    pub unsafe fn set_real(self, value: mreal) {
        *self.real = value;
    }

    #[inline]
    pub unsafe fn set_mtensor(self, tensor: MTensor) {
        *self.tensor = tensor;
    }
}

/// Prefix of `struct st_WolframLibraryData` from `WolframLibrary.h`.
/// Field order matches `WolframLibrary.h` exactly up through `VersionNumber`.
#[repr(C)]
pub struct st_WolframLibraryData {
    pub UTF8String_disown: Option<unsafe extern "C" fn(*mut c_char)>,

    pub MTensor_new: Option<unsafe extern "C" fn(mint, mint, *const mint, *mut MTensor) -> c_int>,
    pub MTensor_free: Option<unsafe extern "C" fn(MTensor)>,
    pub MTensor_clone: Option<unsafe extern "C" fn(MTensor, *mut MTensor) -> c_int>,
    pub MTensor_shareCount: Option<unsafe extern "C" fn(MTensor) -> mint>,
    pub MTensor_disown: Option<unsafe extern "C" fn(MTensor)>,
    pub MTensor_disownAll: Option<unsafe extern "C" fn(MTensor)>,

    pub MTensor_setInteger: Option<unsafe extern "C" fn(MTensor, *mut mint, mint) -> c_int>,
    pub MTensor_setReal: Option<unsafe extern "C" fn(MTensor, *mut mint, mreal) -> c_int>,
    pub MTensor_setComplex: Option<unsafe extern "C" fn(MTensor, *mut mint, mcomplex) -> c_int>,
    pub MTensor_setMTensor: Option<unsafe extern "C" fn(MTensor, MTensor, *mut mint, mint) -> c_int>,

    pub MTensor_getInteger: Option<unsafe extern "C" fn(MTensor, *mut mint, *mut mint) -> c_int>,
    pub MTensor_getReal: Option<unsafe extern "C" fn(MTensor, *mut mint, *mut mreal) -> c_int>,
    pub MTensor_getComplex: Option<unsafe extern "C" fn(MTensor, *mut mint, *mut mcomplex) -> c_int>,
    pub MTensor_getMTensor:
        Option<unsafe extern "C" fn(MTensor, *mut mint, mint, *mut MTensor) -> c_int>,

    pub MTensor_getRank: Option<unsafe extern "C" fn(MTensor) -> mint>,
    pub MTensor_getDimensions: Option<unsafe extern "C" fn(MTensor) -> *const mint>,
    pub MTensor_getType: Option<unsafe extern "C" fn(MTensor) -> mint>,
    pub MTensor_getFlattenedLength: Option<unsafe extern "C" fn(MTensor) -> mint>,
    pub MTensor_getIntegerData: Option<unsafe extern "C" fn(MTensor) -> *mut mint>,
    pub MTensor_getRealData: Option<unsafe extern "C" fn(MTensor) -> *mut mreal>,
    pub MTensor_getComplexData: Option<unsafe extern "C" fn(MTensor) -> *mut mcomplex>,
    pub Message: Option<unsafe extern "C" fn(*const c_char)>,
    pub AbortQ: Option<unsafe extern "C" fn() -> mint>,
    pub getWSLINK: Option<unsafe extern "C" fn(WolframLibraryData) -> *mut c_void>,
    pub processWSLINK: Option<unsafe extern "C" fn(*mut c_void) -> c_int>,
    pub evaluateExpression:
        Option<unsafe extern "C" fn(WolframLibraryData, *mut c_char, c_int, mint, *mut c_void) -> c_int>,
    pub runtimeData: *mut c_void,
    pub compileLibraryFunctions: *mut c_void,
    pub VersionNumber: mint,
}

pub type WolframLibraryData = *mut st_WolframLibraryData;

/// Helper to allocate a Real `MTensor` and copy `data` into it.
pub unsafe fn create_real_tensor(
    lib_data: WolframLibraryData,
    dims: &[mint],
    data: &[f64],
) -> Result<MTensor, errcode_t> {
    let expected_len: usize = dims.iter().map(|&d| d as usize).product();
    if expected_len != data.len() {
        return Err(LIBRARY_DIMENSION_ERROR);
    }

    let mtensor_new = (*lib_data).MTensor_new.ok_or(LIBRARY_FUNCTION_ERROR)?;
    let mtensor_get_real_data = (*lib_data)
        .MTensor_getRealData
        .ok_or(LIBRARY_FUNCTION_ERROR)?;

    let mut tensor: MTensor = std::ptr::null_mut();
    let err = mtensor_new(MTYPE_REAL, dims.len() as mint, dims.as_ptr(), &mut tensor);
    if err != LIBRARY_NO_ERROR {
        return Err(err);
    }

    let dst = mtensor_get_real_data(tensor);
    if dst.is_null() {
        return Err(LIBRARY_MEMORY_ERROR);
    }
    std::ptr::copy_nonoverlapping(data.as_ptr(), dst, data.len());
    Ok(tensor)
}

/// Helper to borrow a rank-3 Real `MTensor` as `(height, width, channels, &[f64])`.
pub unsafe fn read_real_tensor_3d<'a>(
    lib_data: WolframLibraryData,
    tensor: MTensor,
) -> Result<(usize, usize, usize, &'a [f64]), errcode_t> {
    if tensor.is_null() {
        return Err(LIBRARY_TYPE_ERROR);
    }
    let get_rank = (*lib_data).MTensor_getRank.ok_or(LIBRARY_FUNCTION_ERROR)?;
    let get_dims = (*lib_data)
        .MTensor_getDimensions
        .ok_or(LIBRARY_FUNCTION_ERROR)?;
    let get_type = (*lib_data).MTensor_getType.ok_or(LIBRARY_FUNCTION_ERROR)?;
    let get_data = (*lib_data)
        .MTensor_getRealData
        .ok_or(LIBRARY_FUNCTION_ERROR)?;

    if get_type(tensor) != MTYPE_REAL {
        return Err(LIBRARY_TYPE_ERROR);
    }
    if get_rank(tensor) != 3 {
        return Err(LIBRARY_RANK_ERROR);
    }
    let dims_ptr = get_dims(tensor);
    if dims_ptr.is_null() {
        return Err(LIBRARY_DIMENSION_ERROR);
    }
    let h = *dims_ptr.add(0);
    let w = *dims_ptr.add(1);
    let c = *dims_ptr.add(2);
    if h <= 0 || w <= 0 || c != 3 {
        return Err(LIBRARY_DIMENSION_ERROR);
    }
    let data_ptr = get_data(tensor);
    if data_ptr.is_null() {
        return Err(LIBRARY_MEMORY_ERROR);
    }
    let len = (h as usize) * (w as usize) * (c as usize);
    Ok((h as usize, w as usize, c as usize, std::slice::from_raw_parts(data_ptr, len)))
}
