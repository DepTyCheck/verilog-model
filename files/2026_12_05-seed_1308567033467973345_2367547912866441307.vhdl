-- Seed: 1308567033467973345,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity bemwmok is
  port (tnhyz : in time; wiroh : in std_logic_vector(2 downto 4); ruztbuwp : in std_logic_vector(3 downto 4); hpdfkvb : buffer time);
end bemwmok;

architecture shddfxme of bemwmok is
  
begin
  -- Single-driven assignments
  hpdfkvb <= 16#1_D_0_E.31# us;
end shddfxme;

library ieee;
use ieee.std_logic_1164.all;

entity wxd is
  port (raby : out time; c : inout std_logic_vector(4 downto 3); ndzerqj : inout time; dfw : in integer);
end wxd;

library ieee;
use ieee.std_logic_1164.all;

architecture jmglu of wxd is
  signal qrrvgffjk : time;
  signal pczjhf : std_logic_vector(3 downto 4);
  signal jon : time;
  signal hesz : std_logic_vector(3 downto 4);
  signal rdvavisrap : std_logic_vector(2 downto 4);
  signal f : time;
  signal euunjx : std_logic_vector(3 downto 4);
  signal ciimmpj : std_logic_vector(2 downto 4);
  signal ugb : std_logic_vector(2 downto 4);
  signal cfkozoc : time;
begin
  qvgcvd : entity work.bemwmok
    port map (tnhyz => cfkozoc, wiroh => ugb, ruztbuwp => ugb, hpdfkvb => cfkozoc);
  ngq : entity work.bemwmok
    port map (tnhyz => ndzerqj, wiroh => ciimmpj, ruztbuwp => euunjx, hpdfkvb => ndzerqj);
  opaygwkt : entity work.bemwmok
    port map (tnhyz => f, wiroh => rdvavisrap, ruztbuwp => hesz, hpdfkvb => raby);
  org : entity work.bemwmok
    port map (tnhyz => jon, wiroh => ugb, ruztbuwp => pczjhf, hpdfkvb => qrrvgffjk);
  
  -- Single-driven assignments
  jon <= ndzerqj;
  f <= cfkozoc;
  
  -- Multi-driven assignments
  c <= ('W', 'L');
  rdvavisrap <= "";
end jmglu;



-- Seed after: 9777937847032083303,2367547912866441307
