//! Windows transport. The first instance claims the name. Keep a listener
//! alive across replacements so ownership never lapses while Host is running.
use super::LIMIT;
use crate::MAX_FRAME;
use std::{
    fs::File,
    io,
    mem::size_of,
    os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle},
};
use windows::{
    core::{HSTRING, PWSTR},
    Win32::{
        Foundation::{LocalFree, ERROR_PIPE_CONNECTED, ERROR_PIPE_LISTENING, HANDLE, HLOCAL, WAIT_TIMEOUT},
        Security::{Authorization::*, *},
        Storage::FileSystem::{FILE_FLAG_FIRST_PIPE_INSTANCE, PIPE_ACCESS_DUPLEX},
        System::{Pipes::*, Threading::*},
    },
};

fn sid(process: HANDLE) -> io::Result<String> {
    unsafe {
        let mut token = HANDLE::default();
        OpenProcessToken(process, TOKEN_QUERY, &mut token)?;
        let _owned = OwnedHandle::from_raw_handle(token.0);
        // TOKEN_USER and its SID need pointer alignment.
        let mut buf = [0usize; 64];
        let mut len = 0;
        GetTokenInformation(token, TokenUser, Some(buf.as_mut_ptr().cast()), size_of_val(&buf) as u32, &mut len)?;
        let user = &*buf.as_ptr().cast::<TOKEN_USER>();
        let mut ptr = PWSTR::null();
        ConvertSidToStringSidW(user.User.Sid, &mut ptr)?;
        let result = ptr.to_string();
        LocalFree(Some(HLOCAL(ptr.0.cast())));
        result.map_err(io::Error::other)
    }
}

pub(super) struct Factory {
    path: HSTRING,
    user: String,
    acl: PSECURITY_DESCRIPTOR,
}
impl Drop for Factory {
    fn drop(&mut self) {
        unsafe {
            LocalFree(Some(HLOCAL(self.acl.0)));
        }
    }
}
impl Factory {
    pub fn new(path: &str) -> io::Result<Self> {
        if !path.starts_with(r"\\.\pipe\") || path.contains('\0') {
            return Err(io::Error::new(io::ErrorKind::InvalidInput, "expected a local pipe name"));
        }
        let user = sid(unsafe { GetCurrentProcess() })?;
        let dacl = HSTRING::from(format!("D:P(A;;GA;;;{user})"));
        let mut acl = PSECURITY_DESCRIPTOR::default();
        unsafe {
            ConvertStringSecurityDescriptorToSecurityDescriptorW(&dacl, SDDL_REVISION_1, &mut acl, None)?;
        }
        Ok(Self { path: path.into(), user, acl })
    }
    pub fn create(&self, first: bool) -> io::Result<File> {
        let mut mode = PIPE_ACCESS_DUPLEX;
        if first {
            mode |= FILE_FLAG_FIRST_PIPE_INSTANCE;
        }
        let sa = SECURITY_ATTRIBUTES { nLength: size_of::<SECURITY_ATTRIBUTES>() as u32, lpSecurityDescriptor: self.acl.0, ..Default::default() };
        unsafe {
            let h = CreateNamedPipeW(&self.path, mode, PIPE_TYPE_BYTE | PIPE_NOWAIT | PIPE_REJECT_REMOTE_CLIENTS, (LIMIT + 1) as u32, MAX_FRAME as u32, MAX_FRAME as u32, 100, Some(&sa));
            if h.is_invalid() {
                return Err(io::Error::last_os_error());
            }
            Ok(File::from_raw_handle(h.0))
        }
    }
    pub fn accept(&self, pipe: &File) -> io::Result<Option<Identity>> {
        let h = HANDLE(pipe.as_raw_handle());
        unsafe {
            match ConnectNamedPipe(h, None) {
                Err(e) if e.code() == ERROR_PIPE_CONNECTED.to_hresult() => {}
                Err(e) if e.code() == ERROR_PIPE_LISTENING.to_hresult() => return Ok(None),
                Ok(()) => return Ok(None), // nonblocking initial listen
                Err(e) => return Err(e.into()),
            }
            let mut pid = 0;
            GetNamedPipeClientProcessId(h, &mut pid)?;
            let process = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION | PROCESS_SYNCHRONIZE, false, pid)?;
            let owned = OwnedHandle::from_raw_handle(process.0);
            if sid(process)? != self.user {
                return Err(io::ErrorKind::PermissionDenied.into());
            }
            let mut buf = vec![0u16; 32768];
            let mut len = buf.len() as u32;
            QueryFullProcessImageNameW(process, PROCESS_NAME_FORMAT(0), PWSTR(buf.as_mut_ptr()), &mut len)?;
            let executable = String::from_utf16(&buf[..len as usize]).map_err(io::Error::other)?;
            if executable.is_empty() {
                return Err(io::ErrorKind::InvalidData.into());
            }
            Ok(Some(Identity { pid, executable, process: owned }))
        }
    }
}
pub(super) struct Identity {
    pub pid: u32,
    pub executable: String,
    process: OwnedHandle,
}
impl Identity {
    pub fn available(&self, file: &File) -> io::Result<usize> {
        unsafe {
            if WaitForSingleObject(HANDLE(self.process.as_raw_handle()), 0) != WAIT_TIMEOUT {
                return Err(io::ErrorKind::BrokenPipe.into());
            }
            let mut count = 0;
            PeekNamedPipe(HANDLE(file.as_raw_handle()), None, 0, None, Some(&mut count), None)?;
            Ok(count as usize)
        }
    }
}
