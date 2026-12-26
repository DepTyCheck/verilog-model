-- Seed: 6799323959249476266,4483133019030050441

entity iudhzvnsx is
  port (goeltwvut : linkage time);
end iudhzvnsx;

architecture yyukxovzrc of iudhzvnsx is
  
begin
  
end yyukxovzrc;

entity einymayt is
  port (ftjjq : in time);
end einymayt;

architecture jatvia of einymayt is
  signal lyim : time;
  signal rhnmfwnniz : time;
  signal obrwpdh : time;
  signal fevreuk : time;
begin
  nbpr : entity work.iudhzvnsx
    port map (goeltwvut => fevreuk);
  mnkyt : entity work.iudhzvnsx
    port map (goeltwvut => obrwpdh);
  uk : entity work.iudhzvnsx
    port map (goeltwvut => rhnmfwnniz);
  dxqdtruar : entity work.iudhzvnsx
    port map (goeltwvut => lyim);
end jatvia;

library ieee;
use ieee.std_logic_1164.all;

entity camts is
  port (wdj : in integer; rwbkrog : inout real; hm : out std_logic);
end camts;

architecture jraeoakb of camts is
  signal s : time;
  signal xhi : time;
begin
  xungijnnjd : entity work.einymayt
    port map (ftjjq => xhi);
  tdyejwbteu : entity work.iudhzvnsx
    port map (goeltwvut => xhi);
  awszpldesy : entity work.iudhzvnsx
    port map (goeltwvut => s);
  
  -- Single-driven assignments
  rwbkrog <= 1.1;
  
  -- Multi-driven assignments
  hm <= hm;
end jraeoakb;



-- Seed after: 5107349413599362214,4483133019030050441
