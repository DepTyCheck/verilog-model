-- Seed: 3843806592224486156,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity dtddt is
  port (kxugbikglo : inout std_logic; omzei : inout integer; zbwkvrb : buffer std_logic_vector(2 to 1));
end dtddt;

architecture hjndqszt of dtddt is
  
begin
  -- Single-driven assignments
  omzei <= 8#1_1_0#;
end hjndqszt;

entity p is
  port (rnw : in time_vector(0 downto 2); oqee : out integer; yhnbcdgdh : linkage integer);
end p;

library ieee;
use ieee.std_logic_1164.all;

architecture ksdp of p is
  signal u : std_logic_vector(2 to 1);
  signal nyv : std_logic_vector(2 to 1);
  signal w : integer;
  signal syovkcgen : std_logic;
  signal vaqsqdocz : integer;
  signal aclfhlzw : std_logic_vector(2 to 1);
  signal afzevrbu : integer;
  signal cqiwtroi : std_logic;
begin
  d : entity work.dtddt
    port map (kxugbikglo => cqiwtroi, omzei => afzevrbu, zbwkvrb => aclfhlzw);
  lhhvfx : entity work.dtddt
    port map (kxugbikglo => cqiwtroi, omzei => vaqsqdocz, zbwkvrb => aclfhlzw);
  unharau : entity work.dtddt
    port map (kxugbikglo => syovkcgen, omzei => w, zbwkvrb => nyv);
  jvctkdef : entity work.dtddt
    port map (kxugbikglo => cqiwtroi, omzei => oqee, zbwkvrb => u);
  
  -- Multi-driven assignments
  u <= u;
  u <= "";
  cqiwtroi <= cqiwtroi;
end ksdp;

library ieee;
use ieee.std_logic_1164.all;

entity wbisiduqk is
  port (qblsokij : linkage std_logic; pjywuxlcg : linkage real; y : linkage bit_vector(0 downto 3); fcqt : buffer bit_vector(4 downto 1));
end wbisiduqk;

library ieee;
use ieee.std_logic_1164.all;

architecture buexkinylp of wbisiduqk is
  signal xzuwz : integer;
  signal lkfomsa : std_logic;
  signal hhuhyh : std_logic_vector(2 to 1);
  signal wwwus : integer;
  signal epfy : std_logic_vector(2 to 1);
  signal okkst : integer;
  signal vkfbludd : std_logic;
begin
  hrfqqiiji : entity work.dtddt
    port map (kxugbikglo => vkfbludd, omzei => okkst, zbwkvrb => epfy);
  fealbiz : entity work.dtddt
    port map (kxugbikglo => vkfbludd, omzei => wwwus, zbwkvrb => hhuhyh);
  bqedgjvxn : entity work.dtddt
    port map (kxugbikglo => lkfomsa, omzei => xzuwz, zbwkvrb => epfy);
  
  -- Single-driven assignments
  fcqt <= fcqt;
  
  -- Multi-driven assignments
  vkfbludd <= vkfbludd;
end buexkinylp;



-- Seed after: 15750179384305017014,9418493097342925883
