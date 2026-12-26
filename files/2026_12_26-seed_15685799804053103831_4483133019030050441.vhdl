-- Seed: 15685799804053103831,4483133019030050441

entity piogcdhgf is
  port (jzoaseabeg : inout boolean; zcnhl : inout time; kcrmxmn : in real_vector(0 downto 2));
end piogcdhgf;

architecture fqmhaqsu of piogcdhgf is
  
begin
  -- Single-driven assignments
  zcnhl <= 2#110.0# ps;
  jzoaseabeg <= FALSE;
end fqmhaqsu;

entity fryg is
  port (nlnqz : buffer time; tezegkfkj : inout bit);
end fryg;

architecture clvxdn of fryg is
  signal dm : real_vector(0 downto 2);
  signal jjchhqx : boolean;
  signal kcppy : real_vector(0 downto 2);
  signal fqwmg : time;
  signal izbadqc : boolean;
begin
  fwxe : entity work.piogcdhgf
    port map (jzoaseabeg => izbadqc, zcnhl => fqwmg, kcrmxmn => kcppy);
  tf : entity work.piogcdhgf
    port map (jzoaseabeg => jjchhqx, zcnhl => nlnqz, kcrmxmn => dm);
  
  -- Single-driven assignments
  dm <= (others => 0.0);
  kcppy <= (others => 0.0);
  tezegkfkj <= '1';
end clvxdn;

library ieee;
use ieee.std_logic_1164.all;

entity hbbgudui is
  port (n : out integer; ixw : buffer std_logic);
end hbbgudui;

architecture ijy of hbbgudui is
  signal ycpnhlata : real_vector(0 downto 2);
  signal jqfoz : time;
  signal xrk : boolean;
  signal jirsp : real_vector(0 downto 2);
  signal gcly : time;
  signal khavy : boolean;
  signal bizkr : time;
  signal cnzagmj : boolean;
  signal znvld : real_vector(0 downto 2);
  signal hqvuyt : time;
  signal bybijli : boolean;
begin
  unok : entity work.piogcdhgf
    port map (jzoaseabeg => bybijli, zcnhl => hqvuyt, kcrmxmn => znvld);
  llvxinfe : entity work.piogcdhgf
    port map (jzoaseabeg => cnzagmj, zcnhl => bizkr, kcrmxmn => znvld);
  uic : entity work.piogcdhgf
    port map (jzoaseabeg => khavy, zcnhl => gcly, kcrmxmn => jirsp);
  wza : entity work.piogcdhgf
    port map (jzoaseabeg => xrk, zcnhl => jqfoz, kcrmxmn => ycpnhlata);
  
  -- Single-driven assignments
  znvld <= znvld;
  ycpnhlata <= (others => 0.0);
  jirsp <= (others => 0.0);
  n <= 2;
  
  -- Multi-driven assignments
  ixw <= ixw;
  ixw <= ixw;
end ijy;



-- Seed after: 4982888504421880879,4483133019030050441
