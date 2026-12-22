-- Seed: 8956851646844917732,413211961850910359

entity phu is
  port (k : inout severity_level; nulqkmufd : buffer boolean_vector(1 downto 4); gokyrwlned : linkage integer);
end phu;

architecture feqgevfmo of phu is
  
begin
  -- Single-driven assignments
  nulqkmufd <= (others => TRUE);
end feqgevfmo;

library ieee;
use ieee.std_logic_1164.all;

entity nuhuss is
  port (naip : inout std_logic_vector(2 downto 1); aggovj : in integer);
end nuhuss;

architecture lasshfkx of nuhuss is
  signal vevbdasj : integer;
  signal kpbzjofxv : boolean_vector(1 downto 4);
  signal mslfo : severity_level;
  signal c : integer;
  signal sfterkkyfc : boolean_vector(1 downto 4);
  signal kgmczku : severity_level;
begin
  no : entity work.phu
    port map (k => kgmczku, nulqkmufd => sfterkkyfc, gokyrwlned => c);
  vlmgjn : entity work.phu
    port map (k => mslfo, nulqkmufd => kpbzjofxv, gokyrwlned => vevbdasj);
  
  -- Multi-driven assignments
  naip <= "1L";
  naip <= "0L";
end lasshfkx;

entity mylxpzpai is
  port (lxmrpj : linkage integer; fbefd : buffer boolean; vqmbm : buffer time; tw : in integer);
end mylxpzpai;

library ieee;
use ieee.std_logic_1164.all;

architecture utxyr of mylxpzpai is
  signal zsnxibriao : std_logic_vector(2 downto 1);
begin
  afywttxc : entity work.nuhuss
    port map (naip => zsnxibriao, aggovj => tw);
  
  -- Single-driven assignments
  vqmbm <= vqmbm;
  
  -- Multi-driven assignments
  zsnxibriao <= zsnxibriao;
  zsnxibriao <= zsnxibriao;
end utxyr;



-- Seed after: 15004598322101091079,413211961850910359
