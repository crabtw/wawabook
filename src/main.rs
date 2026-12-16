use anyhow::{Result, anyhow};
use jiff::ZonedDateTime;
use jiff::civil::Date;
use scraper::{ElementRef, Html, Selector};
use std::cmp::Ordering;

#[derive(Debug)]
struct BookInfo {
    day: Date,
    name: String,
}

fn main() -> Result<()> {
    let mut args = std::env::args_os();
    args.next();

    let day = match args.next() {
        Some(day) => Date::strptime(b"%Y-%m-%d", day.as_encoded_bytes())?,
        None => ZonedDateTime::now().date(),
    };

    let books = parse(&fetch()?)?;
    for b in books {
        match b.day.cmp(&day) {
            Ordering::Less => return Ok(()),
            Ordering::Equal => {
                println!("{}\t{}\n", b.day.strftime("%Y-%m-%d"), b.name);
            }
            Ordering::Greater => (),
        }
    }

    Ok(())
}

fn parse(page: &str) -> Result<Vec<BookInfo>> {
    #[derive(Debug, Default)]
    struct PartialInfo {
        day: Option<Date>,
        name: Option<String>,
    }

    impl PartialInfo {
        fn set_day(&mut self, day: Date) {
            self.day = Some(day);
        }

        fn set_name(&mut self, name: String) {
            self.name = Some(name);
        }

        fn into_book_info(self) -> Option<BookInfo> {
            match (self.day, self.name) {
                (Some(day), Some(name)) => Some(BookInfo { day, name }),
                _ => None,
            }
        }
    }

    let mut books = Vec::new();

    let html = Html::parse_document(page);
    let sel = Selector::parse(".old-table tbody tr").map_err(|e| anyhow!(e.to_string()))?;

    for tr in html.select(&sel) {
        let mut info = PartialInfo::default();

        for (i, td) in tr.child_elements().enumerate() {
            match i {
                0 => {
                    let text = text(&td);
                    let Ok(day) = Date::strptime("%Y/%m/%d", &text) else {
                        break;
                    };
                    info.set_day(day)
                }
                2 => info.set_name(text(&td)),
                _ => (),
            }
        }

        if let Some(b) = info.into_book_info() {
            books.push(b);
        }
    }

    Ok(books)
}

fn text(e: &ElementRef<'_>) -> String {
    let mut text = String::new();
    for t in e.text() {
        text.push_str(t.trim());
    }
    text
}

fn fetch() -> Result<String> {
    const URL: &str = "https://wawabook.com.tw/comic/0102.html";
    Ok(reqwest::blocking::get(URL)?.text()?)
}
