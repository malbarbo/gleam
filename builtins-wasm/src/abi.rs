// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

//! Reading arguments from and writing results to linear memory, following
//! the layout in `ABI.md`. Every value is 8-aligned and its size is a
//! multiple of 8; pointers and lengths are `u32`.

use alloc::string::String;
use core::slice;

/// # Safety
/// `ptr` and `len` must describe valid UTF-8 bytes in linear memory.
pub unsafe fn str_arg<'a>(ptr: i32, len: i32) -> &'a str {
    unsafe { core::str::from_utf8_unchecked(bytes_arg(ptr, len)) }
}

/// # Safety
/// `ptr` and `len` must describe bytes in linear memory.
pub unsafe fn bytes_arg<'a>(ptr: i32, len: i32) -> &'a [u8] {
    if len == 0 {
        return &[];
    }
    unsafe { slice::from_raw_parts(ptr as usize as *const u8, len as u32 as usize) }
}

/// Writes into a return area.
#[derive(Clone, Copy)]
pub struct Out(pub *mut u8);

impl Out {
    pub fn new(ret: i32) -> Out {
        Out(ret as usize as *mut u8)
    }

    pub fn at(self, offset: usize) -> Out {
        Out(unsafe { self.0.add(offset) })
    }

    pub fn u32(self, v: u32) {
        unsafe { (self.0 as *mut u32).write(v) }
    }

    pub fn f64(self, v: f64) {
        unsafe { (self.0 as *mut f64).write(v) }
    }

    pub fn ptr_len(self, ptr: *const u8, len: usize) {
        self.u32(ptr as usize as u32);
        self.at(4).u32(len as u32);
    }

    /// A `String` pointing to `s`, which must outlive the glue call.
    pub fn str(self, s: &str) {
        self.ptr_len(s.as_ptr(), s.len());
    }

    /// A `String` owning `s`; its bytes stay in the arena until released.
    pub fn string(self, s: String) {
        self.str(s.leak());
    }

    /// `Ok(payload)`, the payload written by `write` at +8.
    pub fn ok(self, write: impl FnOnce(Out)) {
        self.u32(0);
        write(self.at(8));
    }

    pub fn error(self) {
        self.u32(1);
    }

    pub fn result<T>(self, value: Option<T>, write: impl FnOnce(Out, T)) {
        match value {
            Some(v) => self.ok(|out| write(out, v)),
            None => self.error(),
        }
    }
}
