-- Seed: 12322797102097243029,10066901863146277547

entity bfk is
  port (kauz : out integer; lawgjxg : out integer; xfyh : in time);
end bfk;

architecture wcde of bfk is
  
begin
  -- Single-driven assignments
  lawgjxg <= 1;
  kauz <= lawgjxg;
end wcde;

library ieee;
use ieee.std_logic_1164.all;

entity jktqhy is
  port (bb : in time; oqhvpzk : buffer std_logic; d : out std_logic_vector(1 to 4));
end jktqhy;

architecture m of jktqhy is
  
begin
  -- Multi-driven assignments
  d <= ('Z', 'H', 'X', 'X');
  d <= ('W', 'U', 'H', 'H');
  d <= d;
end m;

entity zccwy is
  port (tb : buffer integer);
end zccwy;

architecture yhwmmnn of zccwy is
  signal fkl : integer;
  signal opqrga : integer;
  signal gbebbjpq : integer;
  signal jpz : integer;
  signal nlxopht : integer;
  signal bsq : time;
  signal pow : integer;
  signal j : integer;
begin
  gebbuzkgjo : entity work.bfk
    port map (kauz => j, lawgjxg => pow, xfyh => bsq);
  jn : entity work.bfk
    port map (kauz => nlxopht, lawgjxg => jpz, xfyh => bsq);
  bdpfdssie : entity work.bfk
    port map (kauz => gbebbjpq, lawgjxg => opqrga, xfyh => bsq);
  hgu : entity work.bfk
    port map (kauz => fkl, lawgjxg => tb, xfyh => bsq);
  
  -- Single-driven assignments
  bsq <= bsq;
end yhwmmnn;

library ieee;
use ieee.std_logic_1164.all;

entity vygrt is
  port (muzl : out real; kqzdepqab : buffer std_logic; po : in std_logic);
end vygrt;

library ieee;
use ieee.std_logic_1164.all;

architecture qu of vygrt is
  signal ahgiamxwo : std_logic_vector(1 to 4);
  signal lklslhmx : std_logic;
  signal v : time;
begin
  u : entity work.jktqhy
    port map (bb => v, oqhvpzk => lklslhmx, d => ahgiamxwo);
  vcrawy : entity work.jktqhy
    port map (bb => v, oqhvpzk => lklslhmx, d => ahgiamxwo);
  
  -- Single-driven assignments
  muzl <= 8#6_2_4_4_5.3_5_6_2#;
  v <= 3_1.0 ns;
  
  -- Multi-driven assignments
  ahgiamxwo <= ahgiamxwo;
  lklslhmx <= po;
  kqzdepqab <= 'W';
  lklslhmx <= 'X';
end qu;



-- Seed after: 7911877439059357680,10066901863146277547
