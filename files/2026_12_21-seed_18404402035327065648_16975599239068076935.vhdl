-- Seed: 18404402035327065648,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity wulngmex is
  port (xzoywckxa : out std_logic_vector(2 to 1); tq : in integer; qdrkyon : inout std_logic_vector(4 to 0));
end wulngmex;

architecture uammzphy of wulngmex is
  
begin
  -- Multi-driven assignments
  xzoywckxa <= qdrkyon;
  qdrkyon <= "";
end uammzphy;

library ieee;
use ieee.std_logic_1164.all;

entity pmohbpbqv is
  port (iawkjocsed : linkage std_logic_vector(1 to 0); dp : buffer std_logic);
end pmohbpbqv;

library ieee;
use ieee.std_logic_1164.all;

architecture ocdiljbori of pmohbpbqv is
  signal nmod : std_logic_vector(4 to 0);
  signal qscss : integer;
  signal zjdujrac : std_logic_vector(4 to 0);
  signal lcaigsymgf : integer;
  signal uoandgyw : std_logic_vector(2 to 1);
begin
  oxhoao : entity work.wulngmex
    port map (xzoywckxa => uoandgyw, tq => lcaigsymgf, qdrkyon => zjdujrac);
  kqabjbxw : entity work.wulngmex
    port map (xzoywckxa => uoandgyw, tq => qscss, qdrkyon => nmod);
  
  -- Single-driven assignments
  lcaigsymgf <= qscss;
  qscss <= 8#0_0#;
  
  -- Multi-driven assignments
  zjdujrac <= (others => '0');
  nmod <= uoandgyw;
end ocdiljbori;



-- Seed after: 3580714989705368322,16975599239068076935
