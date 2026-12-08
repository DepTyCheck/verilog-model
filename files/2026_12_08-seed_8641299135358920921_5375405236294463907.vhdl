-- Seed: 8641299135358920921,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity pcgie is
  port (punrbppy : linkage integer; spt : buffer std_logic; nbaotvfa : buffer time; ufqato : in time_vector(0 to 4));
end pcgie;

architecture l of pcgie is
  
begin
  -- Single-driven assignments
  nbaotvfa <= 8#0_6_3_7_0# ms;
end l;

library ieee;
use ieee.std_logic_1164.all;

entity nxbaop is
  port (khutxlbtod : out std_logic_vector(1 to 2); opqltem : out real; tnfwwmu : out real; db : out std_logic_vector(1 downto 3));
end nxbaop;

library ieee;
use ieee.std_logic_1164.all;

architecture qm of nxbaop is
  signal fbjd : time_vector(0 to 4);
  signal sz : time;
  signal iohsbm : std_logic;
  signal mtxf : integer;
begin
  wiwcjztgp : entity work.pcgie
    port map (punrbppy => mtxf, spt => iohsbm, nbaotvfa => sz, ufqato => fbjd);
  
  -- Single-driven assignments
  tnfwwmu <= tnfwwmu;
  fbjd <= fbjd;
  
  -- Multi-driven assignments
  db <= db;
end qm;

library ieee;
use ieee.std_logic_1164.all;

entity xaaqca is
  port (uxtfuht : inout real; qv : linkage std_logic_vector(4 downto 1); bbhqi : out time);
end xaaqca;

library ieee;
use ieee.std_logic_1164.all;

architecture ei of xaaqca is
  signal bxhhpwoa : time_vector(0 to 4);
  signal qx : time;
  signal ktblvbfd : std_logic;
  signal nidpihrod : integer;
  signal nr : std_logic_vector(1 downto 3);
  signal zufuujhnyl : real;
  signal wwt : std_logic_vector(1 to 2);
  signal qdhjnouv : std_logic_vector(1 downto 3);
  signal tpwijmx : real;
  signal xhmq : real;
  signal wfru : std_logic_vector(1 to 2);
begin
  gy : entity work.nxbaop
    port map (khutxlbtod => wfru, opqltem => xhmq, tnfwwmu => tpwijmx, db => qdhjnouv);
  ycqmsdsqm : entity work.nxbaop
    port map (khutxlbtod => wwt, opqltem => zufuujhnyl, tnfwwmu => uxtfuht, db => nr);
  qxyg : entity work.pcgie
    port map (punrbppy => nidpihrod, spt => ktblvbfd, nbaotvfa => qx, ufqato => bxhhpwoa);
  
  -- Multi-driven assignments
  nr <= qdhjnouv;
end ei;

library ieee;
use ieee.std_logic_1164.all;

entity vgcphq is
  port (iyjnqhwk : out std_logic; jg : out std_logic; rw : out integer);
end vgcphq;

library ieee;
use ieee.std_logic_1164.all;

architecture oxjjscjuzj of vgcphq is
  signal vyq : std_logic_vector(1 downto 3);
  signal cgnu : real;
  signal xpxhkyhwgl : real;
  signal jmta : std_logic_vector(1 to 2);
  signal j : time_vector(0 to 4);
  signal fwmmxnl : time;
  signal izrep : std_logic;
  signal kepskyerbo : time;
  signal yvoyobk : std_logic_vector(4 downto 1);
  signal miwwx : real;
begin
  i : entity work.xaaqca
    port map (uxtfuht => miwwx, qv => yvoyobk, bbhqi => kepskyerbo);
  vwlsklwa : entity work.pcgie
    port map (punrbppy => rw, spt => izrep, nbaotvfa => fwmmxnl, ufqato => j);
  yrwuwg : entity work.nxbaop
    port map (khutxlbtod => jmta, opqltem => xpxhkyhwgl, tnfwwmu => cgnu, db => vyq);
  
  -- Single-driven assignments
  j <= j;
end oxjjscjuzj;



-- Seed after: 16816205430189315203,5375405236294463907
