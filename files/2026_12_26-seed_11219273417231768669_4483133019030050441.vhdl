-- Seed: 11219273417231768669,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity mkf is
  port (gmxaalxtyl : inout std_logic; ctemk : in integer_vector(1 to 0));
end mkf;

architecture refxbo of mkf is
  
begin
  
end refxbo;

library ieee;
use ieee.std_logic_1164.all;

entity cfcpnnrho is
  port (xhhemxpsx : inout time; lkthrn : in std_logic; euiwqlou : inout real);
end cfcpnnrho;

library ieee;
use ieee.std_logic_1164.all;

architecture qrtjjxec of cfcpnnrho is
  signal rrzsqmdazo : std_logic;
  signal kcmfu : integer_vector(1 to 0);
  signal vxxkhbvbl : std_logic;
begin
  btcqkdbg : entity work.mkf
    port map (gmxaalxtyl => vxxkhbvbl, ctemk => kcmfu);
  rnrhalgcwe : entity work.mkf
    port map (gmxaalxtyl => rrzsqmdazo, ctemk => kcmfu);
  
  -- Single-driven assignments
  euiwqlou <= 2#10000.11000#;
  xhhemxpsx <= 16#A.0_9_3_6# us;
  kcmfu <= kcmfu;
  
  -- Multi-driven assignments
  vxxkhbvbl <= '1';
  vxxkhbvbl <= 'L';
  vxxkhbvbl <= lkthrn;
end qrtjjxec;

library ieee;
use ieee.std_logic_1164.all;

entity wdqxu is
  port (vfifyjohj : out std_logic; jbwhtict : in std_logic; gzzuqffgqp : buffer std_logic);
end wdqxu;

library ieee;
use ieee.std_logic_1164.all;

architecture c of wdqxu is
  signal rbcisdyrm : std_logic;
  signal ftysr : std_logic;
  signal kga : integer_vector(1 to 0);
  signal xofyvu : std_logic;
begin
  kwrwdrezws : entity work.mkf
    port map (gmxaalxtyl => xofyvu, ctemk => kga);
  yeux : entity work.mkf
    port map (gmxaalxtyl => ftysr, ctemk => kga);
  trsp : entity work.mkf
    port map (gmxaalxtyl => gzzuqffgqp, ctemk => kga);
  ltis : entity work.mkf
    port map (gmxaalxtyl => rbcisdyrm, ctemk => kga);
  
  -- Multi-driven assignments
  vfifyjohj <= 'U';
  gzzuqffgqp <= 'H';
  gzzuqffgqp <= ftysr;
  xofyvu <= vfifyjohj;
end c;

library ieee;
use ieee.std_logic_1164.all;

entity adl is
  port (x : inout std_logic; k : inout std_logic_vector(1 downto 3); iffkvsd : buffer real);
end adl;

library ieee;
use ieee.std_logic_1164.all;

architecture oxlknlci of adl is
  signal huakuq : std_logic;
  signal swjhgibexc : integer_vector(1 to 0);
  signal h : std_logic;
begin
  e : entity work.mkf
    port map (gmxaalxtyl => h, ctemk => swjhgibexc);
  qjw : entity work.wdqxu
    port map (vfifyjohj => h, jbwhtict => x, gzzuqffgqp => huakuq);
  
  -- Single-driven assignments
  iffkvsd <= iffkvsd;
  
  -- Multi-driven assignments
  k <= (others => '0');
  x <= 'W';
  h <= 'W';
end oxlknlci;



-- Seed after: 5593594253987001181,4483133019030050441
