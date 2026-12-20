use anyhow::{Result, anyhow};
use jiff::ZonedDateTime;
use jiff::civil::Date;
use scraper::{ElementRef, Html, Selector};
use std::cmp::Ordering;
use std::time::Duration;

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

    const START_PAGE: u32 = 1;

    for n in START_PAGE.. {
        if n != START_PAGE {
            const TIME: Duration = Duration::from_millis(500);
            std::thread::sleep(TIME);
        }

        let books = if let Some(text) = fetch(n)? {
            parse(&text)?
        } else {
            break;
        };
        for b in books {
            match b.day.cmp(&day) {
                Ordering::Less => return Ok(()),
                Ordering::Equal => {
                    println!("{}\t{}\n", b.day.strftime("%Y-%m-%d"), b.name);
                }
                Ordering::Greater => (),
            }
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
                    let Some(pos) = text.find('(') else {
                        break;
                    };
                    let Ok(day) = Date::strptime("%Y/%m/%d", &text[..pos]) else {
                        break;
                    };
                    info.set_day(day)
                }
                3 => info.set_name(text(&td)),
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

fn fetch(page: u32) -> Result<Option<String>> {
    let suffix = if page > 1 {
        format_args!("-{}", page)
    } else {
        format_args!("")
    };
    let url = format!("https://wawabook.com.tw/comic/0101{}.html", suffix);
    let resp = reqwest::blocking::get(url)?;
    Ok(if resp.status().is_success() {
        Some(resp.text()?)
    } else {
        None
    })
}
