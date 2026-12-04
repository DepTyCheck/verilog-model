-- Seed: 13656918428765364352,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity lv is
  port (cksdsb : in boolean_vector(1 downto 1); xqsnzwi : out std_logic; qpzkky : in real);
end lv;

architecture pllpjrp of lv is
  
begin
  
end pllpjrp;

entity pqxllh is
  port (qiwtqy : in integer; yx : linkage real; vopamu : inout real);
end pqxllh;

library ieee;
use ieee.std_logic_1164.all;

architecture vdirvsgx of pqxllh is
  signal ykghpsf : real;
  signal jdjltxk : std_logic;
  signal zrgrn : std_logic;
  signal aetapvxzm : std_logic;
  signal ap : boolean_vector(1 downto 1);
begin
  zvaz : entity work.lv
    port map (cksdsb => ap, xqsnzwi => aetapvxzm, qpzkky => vopamu);
  dtcuph : entity work.lv
    port map (cksdsb => ap, xqsnzwi => zrgrn, qpzkky => vopamu);
  noexecd : entity work.lv
    port map (cksdsb => ap, xqsnzwi => jdjltxk, qpzkky => ykghpsf);
  
  -- Single-driven assignments
  ap <= ap;
  vopamu <= 1300.0_2_3;
  ykghpsf <= 12231.01;
  
  -- Multi-driven assignments
  zrgrn <= aetapvxzm;
  aetapvxzm <= aetapvxzm;
  aetapvxzm <= aetapvxzm;
end vdirvsgx;



-- Seed after: 11360635341885857451,9127757137519758991
