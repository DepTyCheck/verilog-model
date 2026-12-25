-- Seed: 17855166540501228981,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity mz is
  port (ejaf : buffer real_vector(0 to 1); iqpudqezvd : in std_logic; l : inout std_logic_vector(1 downto 1); yhsjviex : inout real);
end mz;

architecture mxagqz of mz is
  
begin
  -- Single-driven assignments
  yhsjviex <= 8#1.0#;
  
  -- Multi-driven assignments
  l <= (others => 'Z');
  l <= "0";
  l <= l;
  l <= "L";
end mxagqz;

library ieee;
use ieee.std_logic_1164.all;

entity lnzkrqvhe is
  port (iwxygr : out std_logic; iycjpt : linkage time; lnqbnzkvtt : out time);
end lnzkrqvhe;

library ieee;
use ieee.std_logic_1164.all;

architecture nq of lnzkrqvhe is
  signal jodhqqqd : real;
  signal r : real_vector(0 to 1);
  signal grtzeeg : real;
  signal n : std_logic_vector(1 downto 1);
  signal ulvay : std_logic;
  signal xsrzlchxgo : real_vector(0 to 1);
begin
  nzt : entity work.mz
    port map (ejaf => xsrzlchxgo, iqpudqezvd => ulvay, l => n, yhsjviex => grtzeeg);
  xum : entity work.mz
    port map (ejaf => r, iqpudqezvd => iwxygr, l => n, yhsjviex => jodhqqqd);
  
  -- Single-driven assignments
  lnqbnzkvtt <= lnqbnzkvtt;
  
  -- Multi-driven assignments
  iwxygr <= iwxygr;
  iwxygr <= 'Z';
end nq;



-- Seed after: 17049630535743516435,15087613411792430773
