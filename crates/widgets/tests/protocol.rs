use horizon_widgets::{decode_client, encode, Button, ClientMessage, ServerMessage, Widget, MAX_FRAME, VERSION};

#[test]
fn minimal_registration_and_unicode_round_trip() {
    let line = "{\"type\":\"register\",\"version\":1,\"widget\":{\"id\":\"a.b\",\"title\":\"Погода 🌧\"}}\r\n";
    let msg = decode_client(line.as_bytes()).unwrap();
    let widget = Widget { id: "a.b".into(), title: "Погода 🌧".into(), ..Widget::default() };
    assert_eq!(msg, ClientMessage::Register { version: VERSION, widget });
    assert_eq!(decode_client(&encode(&msg).unwrap()).unwrap(), msg);
    let evt = ServerMessage::Event { action: "solve".into(), text: "y′=x\nπ".into() };
    let frame = encode(&evt).unwrap();
    assert_eq!(frame.iter().filter(|&&b| b == b'\n').count(), 1);
    assert_eq!(serde_json::from_slice::<ServerMessage>(&frame).unwrap(), evt);
}

#[test]
fn reject_invalid_frames() {
    for s in [
        r#"{"type":"unregister"}"#.to_owned(),
        "{\"type\":\"unregister\"}\n{}\n".to_owned(),
        "{\"type\":\"register\",\"version\":2,\"widget\":{\"id\":\"id\",\"title\":\"ok\"}}\n".to_owned(),
        "{\"type\":\"update\",\"widget\":{\"id\":\"id\",\"title\":\"ok\",\"script\":\"no\"}}\n".to_owned(),
        "{\"type\":\"update\",\"widget\":{\"id\":\"id\",\"id\":\"other\",\"title\":\"ok\"}}\n".to_owned(),
    ] {
        assert!(decode_client(s.as_bytes()).is_err(), "{s}");
    }
    assert!(decode_client(b"{\xff}\n").is_err());
    let mut frame = encode(&ClientMessage::Unregister).unwrap();
    frame.pop();
    frame.resize(MAX_FRAME - 1, b' ');
    frame.push(b'\n');
    assert!(decode_client(&frame).is_ok());
    frame.insert(0, b' ');
    assert!(decode_client(&frame).is_err());
    assert!(encode(&"a".repeat(MAX_FRAME)).is_err());
}

#[test]
fn validate_boundaries_before_serialization() {
    let good = Widget {
        id: "com.example_1-2".into(),
        title: "я".repeat(64),
        body: "α\nβ\t".repeat(1024),
        color: Some("#e068ff".into()),
        buttons: vec![Button { id: "run".into(), label: "Да".into() }],
        progress: Some(1.0),
        chart: vec![0.0; 1024],
        ..Widget::default()
    };
    good.validate().unwrap();
    for bad in [
        Widget { title: "я".repeat(65), ..good.clone() },
        Widget { title: "a\u{202e}exe".into(), ..good.clone() },
        Widget { id: "a/b".into(), ..good.clone() },
        Widget { color: Some("##33344".into()), ..good.clone() },
        Widget { progress: Some(f64::NAN), ..good.clone() },
        Widget { chart: vec![f64::INFINITY], ..good.clone() },
        Widget { chart: vec![1.; 1025], ..good.clone() },
        Widget { buttons: vec![good.buttons[0].clone(); 2], ..good.clone() },
    ] {
        assert!(bad.validate().is_err());
    }
}

#[test]
fn presentation_is_opt_in() {
    use horizon_widgets::Format;
    let mut widget = Widget { id: "demo".into(), title: "Demo".into(), ..Default::default() };
    assert!(serde_json::to_value(&widget).unwrap().get("format").is_none());
    widget.format = Format::Math;
    let request = ClientMessage::Register { version: VERSION, widget };
    let frame = encode(&request).unwrap();
    assert_eq!(decode_client(&frame).unwrap(), request);
    let s = String::from_utf8(frame).unwrap();
    assert!(s.contains(r#""format":"math""#));
    assert!(decode_client(s.replace("math", "html").as_bytes()).is_err());
}
