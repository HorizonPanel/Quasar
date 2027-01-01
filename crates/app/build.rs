fn main() {
    println!("cargo:rerun-if-changed=res/quasar.ico");
    println!("cargo:rerun-if-changed=res/quasar.manifest");
    let mut res = winresource::WindowsResource::new();
    res.set_icon("res/quasar.ico").set_manifest_file("res/quasar.manifest").set("ProductName", "Quasar").set("FileDescription", "Quasar");
    if let Err(e) = res.compile() {
        println!("cargo:warning=Solver resources unavailable: {e}");
    }
}
