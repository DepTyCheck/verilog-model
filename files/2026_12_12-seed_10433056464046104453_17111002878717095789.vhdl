-- Seed: 10433056464046104453,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity mymwsjx is
  port (salsmbrznc : buffer std_logic_vector(3 to 3); cedp : inout integer; usglorabep : inout integer);
end mymwsjx;

architecture bszrf of mymwsjx is
  
begin
  -- Single-driven assignments
  cedp <= 8#6_2_1_4#;
  usglorabep <= cedp;
  
  -- Multi-driven assignments
  salsmbrznc <= "Z";
  salsmbrznc <= salsmbrznc;
  salsmbrznc <= "W";
end bszrf;

entity rgrtzzazl is
  port (x : inout integer; yprbyz : linkage real; ariryz : linkage time_vector(0 downto 2); xdynysgclo : in time);
end rgrtzzazl;

library ieee;
use ieee.std_logic_1164.all;

architecture caqiptje of rgrtzzazl is
  signal uipiehawh : integer;
  signal wepmslj : std_logic_vector(3 to 3);
  signal hktbjmn : integer;
  signal zpmsej : integer;
  signal jhttvjnpbd : std_logic_vector(3 to 3);
  signal cb : integer;
  signal aorxzleecs : integer;
  signal jm : std_logic_vector(3 to 3);
begin
  kspgadf : entity work.mymwsjx
    port map (salsmbrznc => jm, cedp => aorxzleecs, usglorabep => cb);
  ogxrj : entity work.mymwsjx
    port map (salsmbrznc => jhttvjnpbd, cedp => zpmsej, usglorabep => hktbjmn);
  zedudtobj : entity work.mymwsjx
    port map (salsmbrznc => wepmslj, cedp => uipiehawh, usglorabep => x);
  
  -- Multi-driven assignments
  jm <= "-";
  jm <= jm;
  jm <= (others => 'U');
  jm <= jm;
end caqiptje;



-- Seed after: 8096015989543804512,17111002878717095789
