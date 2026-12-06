-- Seed: 9246836510168299754,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity ot is
  port (p : in std_logic; gzxjh : out real);
end ot;

architecture pqscetjcq of ot is
  
begin
  -- Single-driven assignments
  gzxjh <= 10000.4_4;
end pqscetjcq;

library ieee;
use ieee.std_logic_1164.all;

entity cwpdatjaoc is
  port (znpf : inout std_logic_vector(4 downto 2));
end cwpdatjaoc;

library ieee;
use ieee.std_logic_1164.all;

architecture hbskdxtvr of cwpdatjaoc is
  signal afeikivigc : real;
  signal gkyq : std_logic;
  signal dzokwhdnkt : real;
  signal lv : real;
  signal nyvz : std_logic;
  signal quuhp : real;
  signal pnxuar : std_logic;
begin
  pzy : entity work.ot
    port map (p => pnxuar, gzxjh => quuhp);
  xypc : entity work.ot
    port map (p => nyvz, gzxjh => lv);
  x : entity work.ot
    port map (p => pnxuar, gzxjh => dzokwhdnkt);
  vhwtygln : entity work.ot
    port map (p => gkyq, gzxjh => afeikivigc);
  
  -- Multi-driven assignments
  gkyq <= pnxuar;
  pnxuar <= 'W';
  gkyq <= 'U';
  znpf <= znpf;
end hbskdxtvr;



-- Seed after: 12696344701032346642,15332573895350793837
