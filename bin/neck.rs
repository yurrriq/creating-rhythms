use creating_rhythms::necklace::NecklaceIterator;

fn main() {
    let n = 4;
    for necklace in NecklaceIterator::<u32>::new(n) {
        for bit_index in 0..n {
            if necklace.is_onset_at(bit_index) {
                print!("x")
            } else {
                print!("-")
            }
        }
        println!(" ({})", necklace.value);
    }
}
