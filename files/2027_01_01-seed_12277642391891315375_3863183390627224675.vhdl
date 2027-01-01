-- Seed: 12277642391891315375,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity svu is
  port (rvypkikb : out std_logic; olmguudfd : inout time; hnc : linkage boolean_vector(1 to 2); waibk : inout std_logic_vector(0 to 0));
end svu;

architecture nkg of svu is
  
begin
  -- Single-driven assignments
  olmguudfd <= 0114 ns;
  
  -- Multi-driven assignments
  waibk <= (others => 'H');
end nkg;

library ieee;
use ieee.std_logic_1164.all;

entity pagb is
  port (jorhurkalg : out std_logic_vector(3 to 3); mzvjhecf : linkage time_vector(0 downto 4));
end pagb;

library ieee;
use ieee.std_logic_1164.all;

architecture xaj of pagb is
  signal ecruv : boolean_vector(1 to 2);
  signal pwzpi : time;
  signal tvmyhl : std_logic;
  signal ixsomqbzq : boolean_vector(1 to 2);
  signal dtnq : time;
  signal azdoy : std_logic;
begin
  n : entity work.svu
    port map (rvypkikb => azdoy, olmguudfd => dtnq, hnc => ixsomqbzq, waibk => jorhurkalg);
  xklhilxwr : entity work.svu
    port map (rvypkikb => tvmyhl, olmguudfd => pwzpi, hnc => ecruv, waibk => jorhurkalg);
  
  -- Multi-driven assignments
  jorhurkalg <= jorhurkalg;
  jorhurkalg <= (others => 'L');
end xaj;



-- Seed after: 10692507624384427530,3863183390627224675
