-- Seed: 9832503114634747970,12666732293717370003

entity amcxzasc is
  port (ewexqbmfo : out boolean; wtrsfuvzp : inout time; ooz : in integer; vpjfy : out integer_vector(2 downto 2));
end amcxzasc;

architecture sdv of amcxzasc is
  
begin
  -- Single-driven assignments
  wtrsfuvzp <= wtrsfuvzp;
  vpjfy <= (others => 433);
end sdv;

library ieee;
use ieee.std_logic_1164.all;

entity fk is
  port (nzagswng : linkage real; oadtmwwq : out std_logic; z : inout std_logic_vector(4 to 4));
end fk;

architecture zb of fk is
  signal ymokohahkm : integer_vector(2 downto 2);
  signal tlhu : time;
  signal zhgh : boolean;
  signal uxhldsxib : integer_vector(2 downto 2);
  signal dxemhpsi : integer;
  signal tukasqvip : time;
  signal q : boolean;
begin
  jmvgh : entity work.amcxzasc
    port map (ewexqbmfo => q, wtrsfuvzp => tukasqvip, ooz => dxemhpsi, vpjfy => uxhldsxib);
  ryaalifrko : entity work.amcxzasc
    port map (ewexqbmfo => zhgh, wtrsfuvzp => tlhu, ooz => dxemhpsi, vpjfy => ymokohahkm);
  
  -- Single-driven assignments
  dxemhpsi <= 2#0_0#;
end zb;

library ieee;
use ieee.std_logic_1164.all;

entity n is
  port (srcqnz : inout std_logic; vcq : out integer; qpilljgp : in std_logic_vector(2 downto 0));
end n;

architecture ttiysa of n is
  signal idwhnq : integer_vector(2 downto 2);
  signal nsq : time;
  signal uuibpbtlw : boolean;
  signal yjwoxmjduu : integer_vector(2 downto 2);
  signal dj : integer;
  signal qoqpahswn : time;
  signal ndlzcf : boolean;
begin
  eeu : entity work.amcxzasc
    port map (ewexqbmfo => ndlzcf, wtrsfuvzp => qoqpahswn, ooz => dj, vpjfy => yjwoxmjduu);
  tju : entity work.amcxzasc
    port map (ewexqbmfo => uuibpbtlw, wtrsfuvzp => nsq, ooz => dj, vpjfy => idwhnq);
  
  -- Multi-driven assignments
  srcqnz <= 'L';
  srcqnz <= 'Z';
end ttiysa;

entity k is
  port (akomj : linkage integer; lhtjyv : linkage bit_vector(0 to 2));
end k;

library ieee;
use ieee.std_logic_1164.all;

architecture ftpaeokneu of k is
  signal tnoaeouv : std_logic_vector(2 downto 0);
  signal fyqwnmmwl : integer;
  signal rfgpozukyl : std_logic;
  signal zbtc : std_logic_vector(4 to 4);
  signal sfmv : std_logic;
  signal ajuq : real;
  signal lilfopxc : integer_vector(2 downto 2);
  signal xgpqhhw : integer;
  signal blh : time;
  signal qfadwyovtf : boolean;
begin
  wckdoxmtxd : entity work.amcxzasc
    port map (ewexqbmfo => qfadwyovtf, wtrsfuvzp => blh, ooz => xgpqhhw, vpjfy => lilfopxc);
  uxjns : entity work.fk
    port map (nzagswng => ajuq, oadtmwwq => sfmv, z => zbtc);
  tbsjkpxt : entity work.n
    port map (srcqnz => rfgpozukyl, vcq => fyqwnmmwl, qpilljgp => tnoaeouv);
  
  -- Single-driven assignments
  xgpqhhw <= 1;
  
  -- Multi-driven assignments
  zbtc <= zbtc;
  zbtc <= "W";
end ftpaeokneu;



-- Seed after: 7761947852905962018,12666732293717370003
