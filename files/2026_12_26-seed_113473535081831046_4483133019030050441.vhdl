-- Seed: 113473535081831046,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity ctnzpmk is
  port (plhjtfht : inout std_logic; dhxutk : in real);
end ctnzpmk;

architecture shsfifqk of ctnzpmk is
  
begin
  
end shsfifqk;

entity rj is
  port (hseykipmk : linkage bit; ugazit : out integer);
end rj;

library ieee;
use ieee.std_logic_1164.all;

architecture awkhvqbr of rj is
  signal fqwvwp : std_logic;
  signal lelqpda : real;
  signal fjvab : std_logic;
begin
  q : entity work.ctnzpmk
    port map (plhjtfht => fjvab, dhxutk => lelqpda);
  nhgck : entity work.ctnzpmk
    port map (plhjtfht => fqwvwp, dhxutk => lelqpda);
  
  -- Multi-driven assignments
  fjvab <= fqwvwp;
end awkhvqbr;

entity ztk is
  port (loyvv : linkage integer);
end ztk;

library ieee;
use ieee.std_logic_1164.all;

architecture qaaxyp of ztk is
  signal o : integer;
  signal yzpwctgg : bit;
  signal mkfnsvpchx : real;
  signal id : real;
  signal umjv : std_logic;
begin
  xekylldbka : entity work.ctnzpmk
    port map (plhjtfht => umjv, dhxutk => id);
  hxymkqtx : entity work.ctnzpmk
    port map (plhjtfht => umjv, dhxutk => mkfnsvpchx);
  vfktoic : entity work.rj
    port map (hseykipmk => yzpwctgg, ugazit => o);
  uks : entity work.ctnzpmk
    port map (plhjtfht => umjv, dhxutk => id);
  
  -- Single-driven assignments
  id <= 16#507.5_0_7_8_9#;
  mkfnsvpchx <= 3.1_2;
  
  -- Multi-driven assignments
  umjv <= 'Z';
  umjv <= umjv;
  umjv <= '-';
  umjv <= '1';
end qaaxyp;



-- Seed after: 1986093693570147132,4483133019030050441
