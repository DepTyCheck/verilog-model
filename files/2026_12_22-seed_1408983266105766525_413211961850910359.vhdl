-- Seed: 1408983266105766525,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity fmt is
  port (zfpcva : buffer std_logic_vector(1 downto 1); fmbgpeqis : out time);
end fmt;

architecture i of fmt is
  
begin
  -- Multi-driven assignments
  zfpcva <= zfpcva;
  zfpcva <= "1";
  zfpcva <= (others => 'W');
end i;

library ieee;
use ieee.std_logic_1164.all;

entity hhfth is
  port (jcu : inout real; je : buffer time; aawxzsqcr : in time; lzf : linkage std_logic_vector(0 downto 3));
end hhfth;

library ieee;
use ieee.std_logic_1164.all;

architecture faynf of hhfth is
  signal vaujfcq : time;
  signal vjhc : std_logic_vector(1 downto 1);
  signal jwwixqzqzs : time;
  signal kesqu : std_logic_vector(1 downto 1);
  signal lnugouj : time;
  signal qynyd : std_logic_vector(1 downto 1);
  signal zsuolllq : std_logic_vector(1 downto 1);
begin
  nwtikyzlp : entity work.fmt
    port map (zfpcva => zsuolllq, fmbgpeqis => je);
  jvtbx : entity work.fmt
    port map (zfpcva => qynyd, fmbgpeqis => lnugouj);
  mckympkh : entity work.fmt
    port map (zfpcva => kesqu, fmbgpeqis => jwwixqzqzs);
  nicwvqs : entity work.fmt
    port map (zfpcva => vjhc, fmbgpeqis => vaujfcq);
  
  -- Single-driven assignments
  jcu <= jcu;
  
  -- Multi-driven assignments
  zsuolllq <= vjhc;
  zsuolllq <= zsuolllq;
  zsuolllq <= "U";
  zsuolllq <= (others => 'L');
end faynf;

library ieee;
use ieee.std_logic_1164.all;

entity escpgxhnu is
  port (wjl : inout integer; vmaktw : inout real; zcqctf : buffer std_logic_vector(2 downto 2); cotlkdazsa : linkage character);
end escpgxhnu;

architecture anprugs of escpgxhnu is
  
begin
  -- Single-driven assignments
  vmaktw <= vmaktw;
  wjl <= 8#454#;
  
  -- Multi-driven assignments
  zcqctf <= zcqctf;
  zcqctf <= "-";
end anprugs;



-- Seed after: 14550852001269837744,413211961850910359
