use super::success::{Success, FAIL, OK};
use super::yaml::size_t;
use super::{libc, yaml_emitter_t, PointerExt, YAML_UTF8_ENCODING, YAML_WRITER_ERROR};
use core::ptr::addr_of_mut;

unsafe fn yaml_emitter_set_writer_error(
    emitter: *mut yaml_emitter_t,
    problem: *const libc::c_char,
) -> Success {
    (*emitter).error = YAML_WRITER_ERROR;
    let fresh0 = addr_of_mut!((*emitter).problem);
    *fresh0 = problem;
    FAIL
}

/// Flush the accumulated characters to the output.
pub unsafe fn yaml_emitter_flush(emitter: *mut yaml_emitter_t) -> Success {
    __assert!(!emitter.is_null());
    __assert!(((*emitter).write_handler).is_some());
    __assert!((*emitter).encoding == YAML_UTF8_ENCODING);
    let fresh1 = addr_of_mut!((*emitter).buffer.last);
    *fresh1 = (*emitter).buffer.pointer;
    let fresh2 = addr_of_mut!((*emitter).buffer.pointer);
    *fresh2 = (*emitter).buffer.start;
    if (*emitter).buffer.start == (*emitter).buffer.last {
        return OK;
    }
    if (*emitter).write_handler.expect("non-null function pointer")(
        (*emitter).write_handler_data,
        (*emitter).buffer.start,
        (*emitter)
            .buffer
            .last
            .c_offset_from((*emitter).buffer.start) as size_t,
    ) != 0
    {
        let fresh3 = addr_of_mut!((*emitter).buffer.last);
        *fresh3 = (*emitter).buffer.start;
        let fresh4 = addr_of_mut!((*emitter).buffer.pointer);
        *fresh4 = (*emitter).buffer.start;
        OK
    } else {
        yaml_emitter_set_writer_error(
            emitter,
            b"write error\0" as *const u8 as *const libc::c_char,
        )
    }
}
