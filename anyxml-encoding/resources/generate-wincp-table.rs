#!/usr/bin/env -S cargo +nightly -Zscript
---cargo
[package]
edition = "2024"
[dependencies]
tokio = { version = "=1.52.3", features = ["full"] }
reqwest = { version = "=0.13.3" }
---

use std::fmt::Write;

const MAPPING_TABLE_URL_BASE: &str =
    "http://www.unicode.org/Public/MAPPINGS/VENDORS/MICSFT/WINDOWS/";

async fn gen_wincp_table(name: &str) -> Result<String, Box<dyn std::error::Error>> {
    let text = reqwest::get(format!("{}{}.TXT", MAPPING_TABLE_URL_BASE, name))
        .await?
        .text()
        .await?;

    let mut cp2ucs = [u16::MAX; 256];
    let mut ucs2cp = vec![];
    for line in text.lines() {
        let line = line.trim();
        if line.starts_with('#') || line.is_empty() {
            continue;
        }
        let seg = line
            .split_ascii_whitespace()
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>();
        let cp = seg[0].strip_prefix("0x").unwrap();
        let Some(ucs) = seg[1].strip_prefix("0x") else {
            assert!(seg[1].starts_with("#"));
            continue;
        };

        let cp = u8::from_str_radix(cp, 16).unwrap();
        let ucs = u16::from_str_radix(ucs, 16).unwrap();
        assert_ne!(ucs, u16::MAX);
        cp2ucs[cp as usize] = ucs;
        ucs2cp.push((ucs, cp));
    }
    ucs2cp.sort_unstable();
    assert!(ucs2cp.iter().take(128).all(|p| p.0 == p.1 as u16));

    let mut buf = String::new();
    writeln!(buf, "const {}_TO_UCS: [u16; 128] = [", name)?;
    for &ucs in &cp2ucs[128..] {
        writeln!(buf, "0x{ucs:X},")?;
    }
    writeln!(buf, "];")?;

    writeln!(buf, "const UCS_TO_{}: &[(u16, u8)] = &[", name)?;
    for &(ucs, cp) in &ucs2cp[128..] {
        writeln!(buf, "    (0x{ucs:X}, 0x{cp:X}),")?;
    }
    writeln!(buf, "];")?;
    Ok(buf)
}

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let cwd = std::env::current_dir().unwrap();
    assert!(cwd.ends_with("anyxml"));
    let ret = tokio::try_join!(
        gen_wincp_table("CP874"),
        gen_wincp_table("CP1250"),
        gen_wincp_table("CP1251"),
        gen_wincp_table("CP1252"),
        gen_wincp_table("CP1253"),
        gen_wincp_table("CP1254"),
        gen_wincp_table("CP1255"),
        gen_wincp_table("CP1256"),
        gen_wincp_table("CP1257"),
        gen_wincp_table("CP1258"),
    )?;
    println!(
        "{}{}{}{}{}{}{}{}{}{}",
        ret.0, ret.1, ret.2, ret.3, ret.4, ret.5, ret.6, ret.7, ret.8, ret.9
    );
    Ok(())
}
