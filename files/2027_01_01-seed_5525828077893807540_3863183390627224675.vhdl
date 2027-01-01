-- Seed: 5525828077893807540,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port ( exsonsk : inout std_logic_vector(2 downto 3)
  ; wsocv : buffer std_logic_vector(2 downto 2)
  ; yxuzpudqqj : linkage std_logic_vector(4 to 0)
  ; uglmy : buffer character
  );
end y;

architecture njcvdrfkwv of y is
  
begin
  -- Single-driven assignments
  uglmy <= 'e';
  
  -- Multi-driven assignments
  wsocv <= (others => '0');
  wsocv <= (others => '-');
  wsocv <= wsocv;
end njcvdrfkwv;

library ieee;
use ieee.std_logic_1164.all;

entity lrhmizo is
  port (okippmhp : out real; iwdgbeytr : inout std_logic_vector(1 downto 0); ynuwhhkyy : out std_logic_vector(1 downto 0));
end lrhmizo;

library ieee;
use ieee.std_logic_1164.all;

architecture rsexstk of lrhmizo is
  signal wrxygmo : character;
  signal mmtqrgppx : std_logic_vector(4 to 0);
  signal dvhubrlvu : std_logic_vector(2 downto 2);
  signal t : character;
  signal iglcex : std_logic_vector(2 downto 2);
  signal ct : std_logic_vector(2 downto 3);
begin
  idnvxgt : entity work.y
    port map (exsonsk => ct, wsocv => iglcex, yxuzpudqqj => ct, uglmy => t);
  jqcq : entity work.y
    port map (exsonsk => ct, wsocv => dvhubrlvu, yxuzpudqqj => mmtqrgppx, uglmy => wrxygmo);
  
  -- Single-driven assignments
  okippmhp <= 2#0.1#;
  
  -- Multi-driven assignments
  ynuwhhkyy <= "01";
  iwdgbeytr <= ('0', 'X');
  ynuwhhkyy <= ynuwhhkyy;
end rsexstk;

entity w is
  port (hwmwrcdi : linkage real_vector(1 downto 1); msc : out integer; arbm : inout time; ydkenyezpw : linkage time);
end w;

library ieee;
use ieee.std_logic_1164.all;

architecture bxfzxbc of w is
  signal szromqo : character;
  signal vmm : std_logic_vector(4 to 0);
  signal nvxfatpp : std_logic_vector(2 downto 2);
  signal kix : std_logic_vector(2 downto 3);
  signal rvoalmphay : character;
  signal hgfey : std_logic_vector(4 to 0);
  signal vqinq : std_logic_vector(2 downto 2);
  signal gqdiapud : std_logic_vector(1 downto 0);
  signal mjw : std_logic_vector(1 downto 0);
  signal ti : real;
  signal slkg : character;
  signal ztp : std_logic_vector(2 downto 3);
  signal qcdb : std_logic_vector(2 downto 2);
  signal n : std_logic_vector(2 downto 3);
begin
  fuwwjp : entity work.y
    port map (exsonsk => n, wsocv => qcdb, yxuzpudqqj => ztp, uglmy => slkg);
  di : entity work.lrhmizo
    port map (okippmhp => ti, iwdgbeytr => mjw, ynuwhhkyy => gqdiapud);
  sbvicfu : entity work.y
    port map (exsonsk => ztp, wsocv => vqinq, yxuzpudqqj => hgfey, uglmy => rvoalmphay);
  fv : entity work.y
    port map (exsonsk => kix, wsocv => nvxfatpp, yxuzpudqqj => vmm, uglmy => szromqo);
  
  -- Single-driven assignments
  msc <= 0;
  arbm <= 8#3.6# ns;
  
  -- Multi-driven assignments
  vmm <= (others => '0');
end bxfzxbc;



-- Seed after: 14132525281634091095,3863183390627224675
