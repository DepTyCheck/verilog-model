-- Seed: 5342645583355325836,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity onagxkfuv is
  port (n : linkage std_logic_vector(1 downto 4); hxvqxvpsd : out std_logic; njiqp : inout real);
end onagxkfuv;

architecture pnm of onagxkfuv is
  
begin
  -- Single-driven assignments
  njiqp <= 3.2_2;
  
  -- Multi-driven assignments
  hxvqxvpsd <= '-';
  hxvqxvpsd <= 'H';
  hxvqxvpsd <= 'L';
end pnm;

library ieee;
use ieee.std_logic_1164.all;

entity dpr is
  port (wcqgjx : linkage std_logic_vector(2 to 1); fowm : inout std_logic);
end dpr;

library ieee;
use ieee.std_logic_1164.all;

architecture aojkvq of dpr is
  signal e : real;
  signal ghwgnmrx : real;
  signal axout : std_logic;
  signal aafd : std_logic_vector(1 downto 4);
  signal xzqmuoavua : real;
  signal qyatqzks : std_logic;
  signal xm : std_logic_vector(1 downto 4);
  signal ekfglwfg : real;
  signal naaqqi : std_logic_vector(1 downto 4);
begin
  twkum : entity work.onagxkfuv
    port map (n => naaqqi, hxvqxvpsd => fowm, njiqp => ekfglwfg);
  dbxdmszo : entity work.onagxkfuv
    port map (n => xm, hxvqxvpsd => qyatqzks, njiqp => xzqmuoavua);
  mpdvm : entity work.onagxkfuv
    port map (n => aafd, hxvqxvpsd => axout, njiqp => ghwgnmrx);
  ft : entity work.onagxkfuv
    port map (n => xm, hxvqxvpsd => axout, njiqp => e);
  
  -- Multi-driven assignments
  fowm <= '-';
  fowm <= 'W';
  naaqqi <= naaqqi;
end aojkvq;

entity tzmlzcs is
  port (zb : in time);
end tzmlzcs;

library ieee;
use ieee.std_logic_1164.all;

architecture vvurcm of tzmlzcs is
  signal lizoep : real;
  signal ofbff : std_logic_vector(1 downto 4);
  signal a : std_logic;
  signal xltvkiwdu : std_logic_vector(2 to 1);
begin
  plqpbtdx : entity work.dpr
    port map (wcqgjx => xltvkiwdu, fowm => a);
  ub : entity work.onagxkfuv
    port map (n => ofbff, hxvqxvpsd => a, njiqp => lizoep);
  
  -- Multi-driven assignments
  xltvkiwdu <= xltvkiwdu;
  ofbff <= "";
end vvurcm;



-- Seed after: 8339279798043312823,2091696136730620127
