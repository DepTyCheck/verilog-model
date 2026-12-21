-- Seed: 5672551704942450652,16975599239068076935

entity zko is
  port (gswxauooqh : out integer);
end zko;

architecture oa of zko is
  
begin
  -- Single-driven assignments
  gswxauooqh <= 8#0_7#;
end oa;

entity cuizc is
  port (apspwsv : linkage integer);
end cuizc;

architecture drgq of cuizc is
  
begin
  
end drgq;

library ieee;
use ieee.std_logic_1164.all;

entity uwja is
  port (klooqjl : inout std_logic_vector(4 to 2); qm : in std_logic);
end uwja;

architecture azcqj of uwja is
  signal gyfuuyd : integer;
  signal u : integer;
begin
  ed : entity work.zko
    port map (gswxauooqh => u);
  h : entity work.zko
    port map (gswxauooqh => gyfuuyd);
  
  -- Multi-driven assignments
  klooqjl <= "";
  klooqjl <= klooqjl;
  klooqjl <= (others => '0');
end azcqj;

entity tlsjxv is
  port (ggjeeex : out character; tpcpsh : out string(4 downto 1));
end tlsjxv;

library ieee;
use ieee.std_logic_1164.all;

architecture impadcjhmz of tlsjxv is
  signal lcedmd : std_logic;
  signal fxmvjrlxy : std_logic_vector(4 to 2);
  signal mxopmdnnvm : std_logic;
  signal ztwbm : integer;
  signal fsmha : std_logic;
  signal lxyi : std_logic_vector(4 to 2);
begin
  bdnehsi : entity work.uwja
    port map (klooqjl => lxyi, qm => fsmha);
  l : entity work.zko
    port map (gswxauooqh => ztwbm);
  ni : entity work.uwja
    port map (klooqjl => lxyi, qm => mxopmdnnvm);
  ikmwknz : entity work.uwja
    port map (klooqjl => fxmvjrlxy, qm => lcedmd);
  
  -- Single-driven assignments
  ggjeeex <= ggjeeex;
  tpcpsh <= ('e', 'c', 'i', 'i');
  
  -- Multi-driven assignments
  lcedmd <= mxopmdnnvm;
  mxopmdnnvm <= fsmha;
  lxyi <= (others => '0');
end impadcjhmz;



-- Seed after: 12082439056057426993,16975599239068076935
