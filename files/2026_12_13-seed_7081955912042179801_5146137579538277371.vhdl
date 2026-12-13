-- Seed: 7081955912042179801,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity juoxhiye is
  port (wx : in real; z : out real; ardghhrp : inout boolean_vector(0 downto 3); pxtim : out std_logic);
end juoxhiye;

architecture al of juoxhiye is
  
begin
  -- Single-driven assignments
  ardghhrp <= ardghhrp;
  z <= wx;
end al;

library ieee;
use ieee.std_logic_1164.all;

entity yozzif is
  port (kprix : in std_logic; eoekhmc : out time; aj : inout severity_level);
end yozzif;

library ieee;
use ieee.std_logic_1164.all;

architecture qksufpusxu of yozzif is
  signal x : boolean_vector(0 downto 3);
  signal dcu : real;
  signal q : std_logic;
  signal slpidtj : boolean_vector(0 downto 3);
  signal sqrrjzwck : boolean_vector(0 downto 3);
  signal sogcre : real;
  signal pinwkgxab : std_logic;
  signal ipejd : boolean_vector(0 downto 3);
  signal cgmtw : real;
  signal hnflnltw : real;
begin
  u : entity work.juoxhiye
    port map (wx => hnflnltw, z => cgmtw, ardghhrp => ipejd, pxtim => pinwkgxab);
  dzczq : entity work.juoxhiye
    port map (wx => cgmtw, z => sogcre, ardghhrp => sqrrjzwck, pxtim => pinwkgxab);
  hthbuy : entity work.juoxhiye
    port map (wx => hnflnltw, z => hnflnltw, ardghhrp => slpidtj, pxtim => q);
  hhjtspfcyv : entity work.juoxhiye
    port map (wx => dcu, z => dcu, ardghhrp => x, pxtim => pinwkgxab);
  
  -- Single-driven assignments
  aj <= NOTE;
  eoekhmc <= eoekhmc;
  
  -- Multi-driven assignments
  pinwkgxab <= 'L';
  pinwkgxab <= '-';
  pinwkgxab <= kprix;
end qksufpusxu;



-- Seed after: 15675866271274813607,5146137579538277371
