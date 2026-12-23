-- Seed: 8626717538557761662,4264563900916752515

entity ojyuzvyug is
  port (qwajs : in real);
end ojyuzvyug;

architecture wrqymsyopa of ojyuzvyug is
  
begin
  
end wrqymsyopa;

entity ysl is
  port (hdj : in real_vector(4 downto 0));
end ysl;

architecture mjyjoqpr of ysl is
  signal qphoouiy : real;
  signal wghfaeluz : real;
begin
  hsjfmpg : entity work.ojyuzvyug
    port map (qwajs => wghfaeluz);
  otsjytvpkc : entity work.ojyuzvyug
    port map (qwajs => qphoouiy);
  xaywqs : entity work.ojyuzvyug
    port map (qwajs => wghfaeluz);
  
  -- Single-driven assignments
  wghfaeluz <= 2#0_1.01000#;
  qphoouiy <= 8#55.2722#;
end mjyjoqpr;

entity bvk is
  port (m : inout severity_level; uceu : in time; csdz : inout time; wljejmm : out bit);
end bvk;

architecture cvikhr of bvk is
  signal duccs : real;
  signal inhcdb : real;
  signal wimmlgh : real_vector(4 downto 0);
begin
  rjvwzshhog : entity work.ysl
    port map (hdj => wimmlgh);
  kzxvzmf : entity work.ojyuzvyug
    port map (qwajs => inhcdb);
  tjd : entity work.ysl
    port map (hdj => wimmlgh);
  vqa : entity work.ojyuzvyug
    port map (qwajs => duccs);
  
  -- Single-driven assignments
  duccs <= inhcdb;
end cvikhr;

entity bwf is
  port (dryrcko : linkage character; nrbggrl : inout character);
end bwf;

architecture ubkjoptgiw of bwf is
  signal de : bit;
  signal ldiiltv : time;
  signal v : time;
  signal q : severity_level;
  signal f : real;
begin
  hkldy : entity work.ojyuzvyug
    port map (qwajs => f);
  wee : entity work.bvk
    port map (m => q, uceu => v, csdz => ldiiltv, wljejmm => de);
end ubkjoptgiw;



-- Seed after: 8875190655156070491,4264563900916752515
