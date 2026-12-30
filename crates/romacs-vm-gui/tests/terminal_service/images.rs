use std::io::Write;
use std::os::unix::net::UnixStream;
use std::time::{Duration, Instant};

use romacs_record::{ClassRange, Decoder, Hello, Writer, channel, record};
use romacs_vm::{TerminalBatch, TerminalHost, TerminalPublication};
use romacs_vm_gui::terminal::proto::{self, Cell, Damage, GridDamage, State, kind, write_row};
use romacs_vm_gui::terminal::service::Service;

use super::{View, helper::Helper, single_spaced, size, wait};

fn preview(service: &mut Service, id: u64) -> Box<TerminalBatch> {
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        assert!(Instant::now() < deadline, "no preview");
        service.changed_sessions();
        match service.publication(id).unwrap() {
            TerminalPublication::Delta(batch) if !batch.images.uploads.is_empty() => return batch,
            TerminalPublication::Delta(batch) => service.published(id, batch.revision, true).unwrap(),
            TerminalPublication::Pending => {
                let _ = service.ready().recv_timeout(Duration::from_millis(20));
            }
            TerminalPublication::Disconnected => panic!("helper disconnected"),
        }
    }
}

fn paint(rgb: &str) -> Vec<u8> {
    format!("stty -echo; printf '\\033[?2026h\\033[H\\033_Gq=2,a=t,i=7,f=24,s=1,v=1,m=0;{rgb}\\033\\\\\\033_Gq=2,a=p,i=7,p=1,x=0,y=0,w=1,h=1,c=1,r=1,C=1\\033\\\\\\033[?2026l'\n").into_bytes()
}

#[test]
fn same_id_under_ack_pressure_refresh_and_reattach() {
    let helper = Helper::open(80, 8);
    let mut service = Service::new();
    let id = service.adopt(helper.control(), None, size(80, 8)).unwrap();
    service.send(id, &paint("AQID")).unwrap();
    let first = preview(&mut service, id);
    service.send(id, &paint("BAUG")).unwrap();
    service.published(id, first.revision, true).unwrap();
    let second = preview(&mut service, id);
    assert_eq!(first.images.uploads[0].rgba, [1, 2, 3, 255]);
    assert_eq!(second.images.uploads[0].rgba, [4, 5, 6, 255]);
    assert_ne!(first.images.uploads[0].key, second.images.uploads[0].key);
    assert_eq!(second.images.retired, [first.images.uploads[0].key]);
    service.published(id, second.revision, false).unwrap();
    let reset = preview(&mut service, id);
    assert_eq!(reset.base, 0);
    assert_eq!(reset.images.uploads, second.images.uploads);
    assert!(reset.images.retired.is_empty());
    let other = service.adopt(helper.control(), None, size(80, 8)).unwrap();
    let attached = preview(&mut service, other);
    assert_eq!(attached.base, 0);
    assert_eq!(attached.images, reset.images);
    assert_eq!(attached.grids[0].images, reset.grids[0].images);
    service.close(other).unwrap();
}

#[test]
fn an_image_takes_its_cells_from_the_size_the_session_gave() {
    let mut service = Service::new();
    let mut given = size(80, 8);
    let id = service.create("/bin/sh", "/", given).unwrap();
    // 16 by 16 pixels, blank.
    let show = b"stty -echo; printf '\\033_Gq=2,a=T,f=32,s=16,v=16;%s\\033\\' $(printf '%1366s' '' | tr ' ' A)\n";
    for cells in [2, 8] {
        service.resize(id, given).unwrap();
        service.send(id, show).unwrap();
        let batch = preview(&mut service, id);
        let key = batch.images.uploads[0].key;
        assert_eq!(batch.grids[0].images.iter().filter(|image| image.key == key).count(), cells);
        service.published(id, batch.revision, true).unwrap();
        (given.cell_width, given.cell_height) = (4, 8);
    }
    service.close(id).unwrap();
}

#[test]
fn cell_only_resize_reaches_area_and_character_queries() {
    let mut service = Service::new();
    let id = service.create("/bin/sh", "/", size(80, 8)).unwrap();
    let mut view = View::new();
    service.send(id, b"stty raw -echo; printf 'READY\\r\\n'\n").unwrap();
    wait(&mut service, id, &mut view, |v| v.text.lines().any(|line| line.ends_with("READY")));
    let mut changed = size(80, 8);
    changed.cell_width = 10;
    changed.cell_height = 20;
    service.resize(id, changed).unwrap();
    let replies = b"\x1b[4;160;800t\x1b[6;20;10t";
    let query =
        format!("printf '\\033[14t\\033[16t'; dd bs=1 count={} 2>/dev/null | od -An -tx1; exit\n", replies.len());
    service.send(id, query.as_bytes()).unwrap();
    wait(&mut service, id, &mut view, |v| !v.state.running);
    let expected = replies.iter().map(|b| format!("{b:02x}")).collect::<Vec<_>>().join(" ");
    assert!(single_spaced(&view.text.replace('\n', " ")).contains(&expected), "{}", view.text);
    service.close(id).unwrap();
}

fn v4_screen() -> Vec<u8> {
    let header = Damage {
        base: 0,
        state: State { columns: 8, rows: 1, revision: 1, running: true, ..State::default() },
        grids: vec![GridDamage {
            alternate: false,
            cleared: false,
            reflowed: false,
            drop_history: 0,
            keep_history: 0,
            history: vec![],
            screen: vec![1],
            cursor_line: 0,
            cursor_column: 0,
            cursor_wraps: false,
            rows: vec![],
            reflow: vec![],
            images: std::collections::HashMap::new(),
        }],
        pixels: proto::Pixels::default(),
    };
    let mut wire = Vec::new();
    let header = Writer::default().u32(1).u32(0).bytes(&header.encode()).finish();
    record::encode(0, proto::CLASS, kind::DAMAGE, &header, &mut wire);
    let row = write_row(Writer::default().u8(0).u64(1), &[Cell { c: 'x', ..Cell::default() }]).finish();
    record::encode(0, proto::CLASS, kind::ROWS, &row, &mut wire);
    record::encode(0, proto::CLASS, kind::COMMIT, &[], &mut wire);
    wire
}

#[test]
fn v4_helper_receives_legacy_open_and_queued_resize_and_publishes_rows() {
    let (control, ours) = UnixStream::pair().unwrap();
    let mut service = Service::new();
    let id = service.adopt(ours.into(), None, size(8, 1)).unwrap();
    service.resize(id, size(9, 2)).unwrap();
    let mut fds = Vec::new();
    channel::receive(&control, &mut [0], &mut fds).unwrap();
    let mut stream = UnixStream::from(fds.remove(0));
    stream.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
    let mut wire = Vec::new();
    let class = ClassRange::new(proto::CLASS, proto::NAME, 4..=4);
    Hello { epoch: 0, pid: std::process::id(), classes: vec![class] }.record().encode_into(&mut wire);
    stream.write_all(&wire).unwrap();
    let mut decoder = Decoder::default();
    let mut buf = [0; 4096];
    let mut read = || loop {
        if let Some(record) = decoder.pop().unwrap() {
            break record;
        }
        let count = channel::receive(&stream, &mut buf, &mut Vec::new()).unwrap();
        assert_ne!(count, 0);
        decoder.push(&buf[..count]);
    };
    let hello = Hello::read(&read()).unwrap();
    assert_eq!((hello.classes[0].min, hello.classes[0].max), (4, 5));
    assert_eq!(read().payload, [8, 0, 1, 0]);
    assert_eq!(read().payload, [9, 0, 2, 0]);
    stream.write_all(&v4_screen()).unwrap();
    let mut view = View::new();
    wait(&mut service, id, &mut view, |v| v.text == "x");
    assert_eq!(service.helper_version(id), Some(4));
    service.close(id).unwrap();
}

#[test]
fn reattach_after_losing_the_session_mid_raster() {
    let mut helper = Helper::open(80, 8);
    // Three 1 MiB PIXELS records. The session stops reading after the first.
    helper.send(
        kind::INPUT,
        br"stty -echo; chunk=$(printf '%4096s' '' | tr ' ' A)
printf '\033_Gq=2,a=t,i=7,f=32,s=1024,v=768,m=1;%s\033\\' $chunk
i=1; while [ $i -lt 1023 ]; do printf '\033_Gm=1;%s\033\\' $chunk; i=$((i+1)); done
printf '\033_Gm=0;%s\033\\\033_Gq=2,a=p,i=7,p=1,x=0,y=0,w=1,h=1,c=1,r=1,C=1\033\\' $chunk
",
    );
    helper.disconnect_during_pixels();
    let mut service = Service::new();
    let id = service.adopt(helper.control(), None, size(80, 8)).unwrap();
    let batch = preview(&mut service, id);
    assert_eq!(batch.base, 0);
    let image = &batch.images.uploads[0];
    assert_eq!(image.rgba.len(), 3 << 20);
    assert_eq!(batch.grids[0].images[0].key, image.key);
    service.close(id).unwrap();
}

#[test]
fn real_helper_images_reach_vm_frame_and_disappear_on_delete() {
    let mut vm = romacs_vm::Vm::new();
    vm.set_frame_geometry(1000, 600, 20, 10).unwrap();
    vm.set_display_host(Some(Box::new(romacs_vm_gui::fonts::Display::new().unwrap())));
    assert!(vm.open_display());
    vm.set_terminal_host(Some(Box::new(Service::new()))).unwrap();
    vm.eval_source(
        "(setq img-buf (get-buffer-create \"terminal-images\")) \
         (set-buffer img-buf) (set-window-buffer (selected-window) img-buf) \
         (setq img-id (romacs--term-create \"/bin/sh\" \"/\" 80 8))",
    )
    .unwrap();
    let wait_frame = |vm: &mut romacs_vm::Vm, marker: &str| {
        let deadline = Instant::now() + Duration::from_secs(8);
        loop {
            vm.poll_terminal_output().unwrap();
            let view = vm.frame_snapshot(1000, 600).unwrap().windows.into_iter().next().unwrap().snapshot;
            if view.text.utf8.contains(marker) {
                return view;
            }
            assert!(Instant::now() < deadline, "terminal image marker {marker:?} did not reach VM frame");
            std::thread::sleep(Duration::from_millis(5));
        }
    };
    vm.terminal_send(
        1,
        b"stty -echo; printf '\\033[2J\\033[HHi\\033_Gq=2,a=t,i=7,f=24,s=2,v=1,m=0;AQIDBAUG\\033\\\\\\033_Gq=2,a=p,i=7,p=1,x=0,y=0,w=2,h=1,c=1,r=1,C=1\\033\\\\\\nIMG_SHOWN\\n'; read go; printf '\\033_Gq=2,a=d,d=I,i=7\\033\\\\IMG_GONE\\n'; read stop\n",
    )
    .unwrap();
    let shown = wait_frame(&mut vm, "IMG_SHOWN\n");
    let hi = shown.text.utf8.rfind("Hi ").unwrap();
    assert_eq!(shown.images.len(), 1);
    assert_eq!(shown.images[0].byte, hi + 2);
    assert!(shown.images[0].fit_cell);
    assert_eq!((shown.images[0].source, shown.images[0].full), ((0, 0, 2, 1), (2, 1)));
    vm.terminal_send(1, b"go\n").unwrap();
    let gone = wait_frame(&mut vm, "IMG_GONE\n");
    assert!(gone.images.is_empty());
    vm.eval_source("(romacs--term-close img-id)").unwrap();
}
