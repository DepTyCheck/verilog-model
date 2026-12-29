-- Seed: 320678306213946973,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity jjjtldnsq is
  port (gvtvbhjr : inout real; xy : in bit; fht : out std_logic);
end jjjtldnsq;

architecture wszdvswsl of jjjtldnsq is
  
begin
  -- Multi-driven assignments
  fht <= 'X';
end wszdvswsl;

entity aorzlcvpiu is
  port (anrc : in time; fuzqfw : in boolean; idcyul : buffer real);
end aorzlcvpiu;

library ieee;
use ieee.std_logic_1164.all;

architecture s of aorzlcvpiu is
  signal mbsxzezuk : std_logic;
  signal xnh : bit;
  signal iuhzusg : real;
  signal yqrorxqjo : real;
  signal wtvx : std_logic;
  signal kxdzkadco : bit;
begin
  hqkroqz : entity work.jjjtldnsq
    port map (gvtvbhjr => idcyul, xy => kxdzkadco, fht => wtvx);
  sng : entity work.jjjtldnsq
    port map (gvtvbhjr => yqrorxqjo, xy => kxdzkadco, fht => wtvx);
  hz : entity work.jjjtldnsq
    port map (gvtvbhjr => iuhzusg, xy => xnh, fht => mbsxzezuk);
  
  -- Single-driven assignments
  xnh <= kxdzkadco;
  kxdzkadco <= kxdzkadco;
  
  -- Multi-driven assignments
  mbsxzezuk <= mbsxzezuk;
end s;

entity mheq is
  port (iziwm : in boolean_vector(2 to 2));
end mheq;

architecture ajgsn of mheq is
  signal a : real;
  signal onqptmmo : time;
  signal ozoqdfcax : real;
  signal mvceqjlov : boolean;
  signal r : time;
begin
  ug : entity work.aorzlcvpiu
    port map (anrc => r, fuzqfw => mvceqjlov, idcyul => ozoqdfcax);
  usx : entity work.aorzlcvpiu
    port map (anrc => onqptmmo, fuzqfw => mvceqjlov, idcyul => a);
end ajgsn;



-- Seed after: 2960842440104347926,12666732293717370003
