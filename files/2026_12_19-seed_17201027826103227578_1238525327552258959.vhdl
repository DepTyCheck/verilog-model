-- Seed: 17201027826103227578,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity ro is
  port (u : out std_logic; nln : inout integer_vector(0 to 1));
end ro;

architecture cojijecmk of ro is
  
begin
  -- Multi-driven assignments
  u <= u;
  u <= '0';
  u <= 'U';
end cojijecmk;

entity kmx is
  port (xsnkucl : in severity_level; paz : out integer);
end kmx;

library ieee;
use ieee.std_logic_1164.all;

architecture e of kmx is
  signal opuxuqbeng : integer_vector(0 to 1);
  signal smxmhs : std_logic;
  signal oerdx : integer_vector(0 to 1);
  signal abffepx : std_logic;
begin
  luejzt : entity work.ro
    port map (u => abffepx, nln => oerdx);
  pkd : entity work.ro
    port map (u => smxmhs, nln => opuxuqbeng);
  
  -- Single-driven assignments
  paz <= 2#10#;
  
  -- Multi-driven assignments
  abffepx <= 'H';
  abffepx <= abffepx;
  smxmhs <= 'W';
  abffepx <= abffepx;
end e;

entity ot is
  port (sufna : inout bit_vector(2 downto 0); qcuk : buffer integer; vjl : inout integer; wjglymv : in real);
end ot;

library ieee;
use ieee.std_logic_1164.all;

architecture iwnrgdf of ot is
  signal ed : integer_vector(0 to 1);
  signal ezxua : std_logic;
begin
  euijo : entity work.ro
    port map (u => ezxua, nln => ed);
  
  -- Single-driven assignments
  vjl <= 1_2_4_2;
  sufna <= ('0', '0', '0');
  qcuk <= vjl;
end iwnrgdf;

entity i is
  port (dtl : in time; lyfk : linkage real);
end i;

library ieee;
use ieee.std_logic_1164.all;

architecture ou of i is
  signal wrdwbww : integer_vector(0 to 1);
  signal mlxnope : integer_vector(0 to 1);
  signal n : std_logic;
  signal kboditx : integer;
  signal loqcbmklos : severity_level;
begin
  pe : entity work.kmx
    port map (xsnkucl => loqcbmklos, paz => kboditx);
  whmuofmu : entity work.ro
    port map (u => n, nln => mlxnope);
  p : entity work.ro
    port map (u => n, nln => wrdwbww);
  
  -- Single-driven assignments
  loqcbmklos <= loqcbmklos;
  
  -- Multi-driven assignments
  n <= n;
  n <= '0';
  n <= n;
  n <= n;
end ou;



-- Seed after: 15406174784357349167,1238525327552258959
