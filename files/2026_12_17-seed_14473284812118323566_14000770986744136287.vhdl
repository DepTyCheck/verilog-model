-- Seed: 14473284812118323566,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity xyymsfw is
  port (yczkjmtoxi : inout std_logic; uhxmuoeiv : buffer bit; imi : buffer time; qpecthge : linkage std_logic_vector(2 to 3));
end xyymsfw;

architecture nbwi of xyymsfw is
  
begin
  -- Single-driven assignments
  imi <= imi;
  uhxmuoeiv <= uhxmuoeiv;
  
  -- Multi-driven assignments
  yczkjmtoxi <= yczkjmtoxi;
end nbwi;

library ieee;
use ieee.std_logic_1164.all;

entity ktq is
  port (t : out std_logic_vector(0 to 4));
end ktq;

library ieee;
use ieee.std_logic_1164.all;

architecture pxrer of ktq is
  signal wp : time;
  signal cjvyjhd : bit;
  signal vhssm : time;
  signal sljtuuycbd : bit;
  signal xrincdtnr : std_logic_vector(2 to 3);
  signal tchffpnomy : time;
  signal ynog : bit;
  signal m : std_logic;
begin
  fyxsnilr : entity work.xyymsfw
    port map (yczkjmtoxi => m, uhxmuoeiv => ynog, imi => tchffpnomy, qpecthge => xrincdtnr);
  ol : entity work.xyymsfw
    port map (yczkjmtoxi => m, uhxmuoeiv => sljtuuycbd, imi => vhssm, qpecthge => xrincdtnr);
  inlkscnb : entity work.xyymsfw
    port map (yczkjmtoxi => m, uhxmuoeiv => cjvyjhd, imi => wp, qpecthge => xrincdtnr);
  
  -- Multi-driven assignments
  t <= "1WXXW";
  t <= t;
  t <= t;
end pxrer;

library ieee;
use ieee.std_logic_1164.all;

entity ozctfusmf is
  port (jqv : out std_logic);
end ozctfusmf;

library ieee;
use ieee.std_logic_1164.all;

architecture qo of ozctfusmf is
  signal welwb : std_logic_vector(0 to 4);
  signal lzxi : std_logic_vector(0 to 4);
  signal rx : std_logic_vector(2 to 3);
  signal thl : time;
  signal aawwbs : bit;
begin
  ridflxons : entity work.xyymsfw
    port map (yczkjmtoxi => jqv, uhxmuoeiv => aawwbs, imi => thl, qpecthge => rx);
  kbacyisd : entity work.ktq
    port map (t => lzxi);
  jn : entity work.ktq
    port map (t => welwb);
  rcxkgz : entity work.ktq
    port map (t => lzxi);
  
  -- Multi-driven assignments
  jqv <= jqv;
end qo;



-- Seed after: 711136312716331306,14000770986744136287
