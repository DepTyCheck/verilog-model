-- Seed: 11278275287893989952,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity uvxspdmww is
  port (ckq : out bit; prkkcdm : in std_logic_vector(2 to 1); ajiibptkw : out std_logic_vector(2 downto 4));
end uvxspdmww;

architecture oqa of uvxspdmww is
  
begin
  -- Single-driven assignments
  ckq <= '1';
  
  -- Multi-driven assignments
  ajiibptkw <= ajiibptkw;
  ajiibptkw <= "";
end oqa;

entity pn is
  port (bcu : in boolean; bmc : inout boolean);
end pn;

library ieee;
use ieee.std_logic_1164.all;

architecture kufuriao of pn is
  signal cpparzgyd : std_logic_vector(2 downto 4);
  signal fmctvrze : std_logic_vector(2 to 1);
  signal quwecfgm : bit;
  signal fvks : std_logic_vector(2 downto 4);
  signal edlywkxm : std_logic_vector(2 to 1);
  signal tv : bit;
begin
  oqjsyl : entity work.uvxspdmww
    port map (ckq => tv, prkkcdm => edlywkxm, ajiibptkw => fvks);
  tmon : entity work.uvxspdmww
    port map (ckq => quwecfgm, prkkcdm => fmctvrze, ajiibptkw => cpparzgyd);
  
  -- Single-driven assignments
  bmc <= TRUE;
  
  -- Multi-driven assignments
  fmctvrze <= edlywkxm;
  fmctvrze <= fmctvrze;
  edlywkxm <= fvks;
end kufuriao;

library ieee;
use ieee.std_logic_1164.all;

entity fe is
  port (ahyo : in std_logic; jbo : out std_logic_vector(0 to 1); rusydtosgq : in std_logic; px : linkage std_logic);
end fe;

library ieee;
use ieee.std_logic_1164.all;

architecture rr of fe is
  signal ntaammrpd : std_logic_vector(2 downto 4);
  signal oanqwcfzp : std_logic_vector(2 to 1);
  signal fxh : bit;
begin
  f : entity work.uvxspdmww
    port map (ckq => fxh, prkkcdm => oanqwcfzp, ajiibptkw => ntaammrpd);
  
  -- Multi-driven assignments
  jbo <= ('L', 'W');
end rr;

entity rgmdb is
  port (fdkwwqmrt : buffer time; pwdug : linkage integer; amvf : in real);
end rgmdb;

architecture oh of rgmdb is
  
begin
  -- Single-driven assignments
  fdkwwqmrt <= fdkwwqmrt;
end oh;



-- Seed after: 7468820131494094878,7483803100266808925
