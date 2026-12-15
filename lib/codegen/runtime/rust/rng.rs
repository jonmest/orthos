#[allow(dead_code)]
struct Rng(u64);
#[allow(dead_code)]
impl Rng {
    fn new(seed: u64) -> Self { Self(if seed == 0 { 0x9e3779b97f4a7c15 } else { seed }) }
    fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13; x ^= x >> 7; x ^= x << 17;
        self.0 = x;
        x
    }
    fn range_i64(&mut self, lo: i64, hi: i64) -> i64 {
        let span = (hi - lo + 1) as u64;
        lo + (self.next_u64() % span) as i64
    }
    fn pick_str(&mut self) -> String {
        let pool = ["", "a", "b", "x", "id-1", "id-2"];
        pool[(self.next_u64() as usize) % pool.len()].to_string()
    }
}
