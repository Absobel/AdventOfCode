mod days;

fn usage() {
    println!("Usage: cargo run -- <day> <1|2> [test]");
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    if args.len() != 3 && args.len() != 4 {
        usage();
        return;
    }
    
    let is_test = args.len() == 4 && args[3] == "test";

    days::run(&args[1], &args[2], is_test);
}
