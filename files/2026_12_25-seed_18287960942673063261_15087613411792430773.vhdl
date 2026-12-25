-- Seed: 18287960942673063261,15087613411792430773

entity dhzm is
  port (wshzs : in boolean_vector(4 downto 3));
end dhzm;

architecture tsjfcr of dhzm is
  
begin
  
end tsjfcr;

library ieee;
use ieee.std_logic_1164.all;

entity kunkerzz is
  port (brltfki : inout string(5 downto 3); hkqxh : out std_logic_vector(2 downto 0); r : in time; hh : out real_vector(0 downto 0));
end kunkerzz;

architecture snkt of kunkerzz is
  signal bunpcbj : boolean_vector(4 downto 3);
  signal blpwy : boolean_vector(4 downto 3);
begin
  pjwejrao : entity work.dhzm
    port map (wshzs => blpwy);
  mpbei : entity work.dhzm
    port map (wshzs => bunpcbj);
  
  -- Multi-driven assignments
  hkqxh <= hkqxh;
end snkt;

library ieee;
use ieee.std_logic_1164.all;

entity kbnnqddib is
  port (vacyqdmsqc : inout std_logic; wpiz : buffer real);
end kbnnqddib;

library ieee;
use ieee.std_logic_1164.all;

architecture nc of kbnnqddib is
  signal bkeqkchaje : real_vector(0 downto 0);
  signal k : string(5 downto 3);
  signal mqkzvje : real_vector(0 downto 0);
  signal kcwtu : std_logic_vector(2 downto 0);
  signal gkakol : string(5 downto 3);
  signal amswx : real_vector(0 downto 0);
  signal w : time;
  signal gtxvxid : std_logic_vector(2 downto 0);
  signal rompkrf : string(5 downto 3);
  signal rsbunrfn : boolean_vector(4 downto 3);
begin
  qb : entity work.dhzm
    port map (wshzs => rsbunrfn);
  bkvf : entity work.kunkerzz
    port map (brltfki => rompkrf, hkqxh => gtxvxid, r => w, hh => amswx);
  coeyjxek : entity work.kunkerzz
    port map (brltfki => gkakol, hkqxh => kcwtu, r => w, hh => mqkzvje);
  d : entity work.kunkerzz
    port map (brltfki => k, hkqxh => gtxvxid, r => w, hh => bkeqkchaje);
  
  -- Single-driven assignments
  wpiz <= wpiz;
  rsbunrfn <= (TRUE, FALSE);
  w <= 8#5_2_1_0_0# ms;
  
  -- Multi-driven assignments
  gtxvxid <= ('L', '0', 'X');
  kcwtu <= gtxvxid;
end nc;



-- Seed after: 8486198267312067389,15087613411792430773
