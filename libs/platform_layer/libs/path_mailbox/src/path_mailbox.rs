use platform_layer_types::{CustomEvent, EventSender, PidKind};

use std::path::PathBuf;
use std::sync::mpsc::{channel, Receiver, Sender};
use std::thread::JoinHandle;
use std::time::Duration;

#[derive(Debug)]
pub enum Thread {
    Quit,
}

pub struct Paths {
    pub running_lock: PathBuf,
    pub mailbox: PathBuf,
}

pub fn start_thread(
    paths: Paths,
    proxy: impl EventSender,
    on_shutdown: fn(PathBuf),
) -> (Sender<Thread>, JoinHandle<()>) {
    // into the path mailbox thread
    let (in_sink, in_source) = channel();

    let join_handle = std::thread::Builder::new()
        .name("path_mailbox".to_string())
        .spawn(make_closure(
            paths,
            proxy,
            on_shutdown,
            in_source,
        ))
        .expect("Could not start path_mailbox thread!");

    (in_sink, join_handle)
}

fn make_closure(
    paths: Paths,
    proxy: impl EventSender + Clone,
    on_shutdown: fn(PathBuf),
    in_source: Receiver<Thread>,
) -> impl FnOnce() {
    move || {
        proxy.send(
            CustomEvent::Pid(
                PidKind::PathMailbox,
                std::process::id()
            )
        );

        loop {
            std::thread::sleep(Duration::from_millis(50));

            match step(&paths, proxy.clone(), &in_source) {
                std::ops::ControlFlow::Break(_) => {
                    (on_shutdown)(paths.running_lock);
                    return
                },
                std::ops::ControlFlow::Continue(_) => continue,
            }
        }
    }
}

fn step(
    paths: &Paths,
    proxy: impl EventSender + Clone,
    in_source: &Receiver<Thread>,
) -> std::ops::ControlFlow<()> {
    if let Ok(message) = in_source.try_recv() {
        use Thread::*;
        match message {
            Quit => {
                return std::ops::ControlFlow::Break(());
            },
        }
    }

    // If we got an error we should still keep this thread going
    // in case the error is temporary.
    macro_rules! continue_if_err {
        ($result: expr) => {
            match $result {
                Ok(x) => {x},
                Err(_) => {
                    return std::ops::ControlFlow::Continue(());
                }
            }
        }
    }

    let path_mailbox_string = continue_if_err!(
        std::fs::read_to_string(
            &paths.mailbox
        )
    );

    // We want to replace the file with a blank one.
    // Not writing anything to the file achieves this.
    continue_if_err!(
        atomically::write(
            &paths.mailbox,
            atomically::Overwrites::Allow,
            |_| Ok(())
        )
    );

    for line in path_mailbox_string.lines() {
        proxy.send(CustomEvent::OpenFile(
            // We don't know the CWD of the instance that put
            // this in the mailbox, so it does not make sense
            // to canonicalize this path ourselves. The code
            // putting the line in here must do that.
            // ... That said, it's convenient to fuse the
            // canonicalization and position parsing, so any
            // canonicalizing that happens shouldn't hurt,
            // given the path is canonical already.
            std::path::PathBuf::from(line)
        ));
    }

    std::ops::ControlFlow::Continue(())
}

#[cfg(test)]
mod step_does_not_panic {
    use super::*;

    fn on_these_inputs() {
        let (in_sink, in_source) = channel();

        let paths = get_test_paths();

        write_path_list(
            &paths,
            "./test-scratch/some-example-path-step",
        ).expect("write_path_list should work");

        #[derive(Clone, Debug)]
        struct Proxy;

        impl EventSender for Proxy {
            fn send(&self, _: CustomEvent) {}
        }

        let proxy = Proxy;

        fn on_shutdown(_: PathBuf) {}

        in_sink.send(Thread::Quit);

        step(
            &paths,
            proxy,
            &in_source,
        );
    }
}

pub fn write_path_list(paths: &Paths, path_list: &str) -> Result<(), std::io::Error> {
    use std::io::Write;
    use atomically::Overwrites;

    atomically::write(
        &paths.mailbox,
        Overwrites::Allow,
        |f| {
            f.write_all(path_list.as_bytes())
        }
    )
}

#[cfg(test)]
fn get_test_paths() -> Paths {
    Paths {
        running_lock: PathBuf::from("./test-scratch/running.lock"),
        mailbox: PathBuf::from("./test-scratch/mailbox/"),
    }
}

#[cfg(test)]
mod make_closures_return_value_does_not_panic {
    use super::*;

    fn when_passed_these_messages() {
        let (in_sink, in_source) = channel();

        let paths = get_test_paths();

        write_path_list(
            &paths,
            "./test-scratch/some-example-path",
        ).expect("write_path_list should work");

        #[derive(Clone, Debug)]
        struct Proxy;

        impl EventSender for Proxy {
            fn send(&self, _: CustomEvent) {}
        }

        let proxy = Proxy;

        fn on_shutdown(_: PathBuf) {}

        let closure = make_closure(
            paths,
            proxy,
            on_shutdown,
            in_source,
        );

        // TODO fill up queues with stuff before calling this.
        // Hopefully we don't need to actually start a thread

        in_sink.send(Thread::Quit);

        closure();
    }
}

#[cfg(test)]
mod start_thread_does_not_panic {
    use super::*;

    fn dummy_on_shutdown(_: PathBuf) {}

    #[derive(Clone, Debug, Default)]
    struct DummyEventSender;

    impl EventSender for DummyEventSender {
        fn send(&self, _: CustomEvent) {}
    }

    #[test]
    fn on_immeadiate_join() {
        let (in_sink, join_handle) = start_thread(
            get_test_paths(),
            DummyEventSender::default(),
            dummy_on_shutdown,
        );

        in_sink.send(Thread::Quit).expect("Sending Quit should work");

        let _ = join_handle.join();
    }
}