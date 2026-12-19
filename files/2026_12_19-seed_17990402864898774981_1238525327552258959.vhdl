-- Seed: 17990402864898774981,1238525327552258959

entity fu is
  port (octynpuw : buffer integer);
end fu;

architecture r of fu is
  
begin
  -- Single-driven assignments
  octynpuw <= octynpuw;
end r;

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (scese : linkage std_logic; blgjuwiod : out string(3 to 5));
end p;

architecture ifsrp of p is
  signal puvnfnpgdi : integer;
begin
  z : entity work.fu
    port map (octynpuw => puvnfnpgdi);
end ifsrp;

entity lbpcg is
  port (zlazlfxvni : buffer integer);
end lbpcg;

library ieee;
use ieee.std_logic_1164.all;

architecture mfqkouyld of lbpcg is
  signal f : integer;
  signal vrfcuknzb : string(3 to 5);
  signal qkfpor : std_logic;
  signal vkuzntr : integer;
begin
  bhaivvezn : entity work.fu
    port map (octynpuw => vkuzntr);
  qqyqrctda : entity work.p
    port map (scese => qkfpor, blgjuwiod => vrfcuknzb);
  lnatqlwzk : entity work.fu
    port map (octynpuw => zlazlfxvni);
  dddzxqxqx : entity work.fu
    port map (octynpuw => f);
  
  -- Multi-driven assignments
  qkfpor <= 'Z';
  qkfpor <= '-';
  qkfpor <= '-';
end mfqkouyld;

entity zetrkagt is
  port (qr : out real);
end zetrkagt;

architecture ozwx of zetrkagt is
  
begin
  -- Single-driven assignments
  qr <= qr;
end ozwx;



-- Seed after: 12103094044253424005,1238525327552258959
