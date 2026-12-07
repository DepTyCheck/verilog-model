-- Seed: 11534974971292270025,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity rtebnlqp is
  port (udfsjx : in std_logic_vector(2 downto 2); llwfpm : linkage string(5 downto 3));
end rtebnlqp;

architecture i of rtebnlqp is
  
begin
  
end i;

entity xdkxfidzc is
  port (dbe : inout boolean);
end xdkxfidzc;

library ieee;
use ieee.std_logic_1164.all;

architecture nowvamur of xdkxfidzc is
  signal grvo : string(5 downto 3);
  signal vvesbcgn : std_logic_vector(2 downto 2);
begin
  hsttmvuv : entity work.rtebnlqp
    port map (udfsjx => vvesbcgn, llwfpm => grvo);
  
  -- Single-driven assignments
  dbe <= FALSE;
  
  -- Multi-driven assignments
  vvesbcgn <= vvesbcgn;
  vvesbcgn <= vvesbcgn;
end nowvamur;

entity bok is
  port (monrtqyzu : out bit);
end bok;

architecture le of bok is
  signal wovxhdklzu : boolean;
begin
  cmzd : entity work.xdkxfidzc
    port map (dbe => wovxhdklzu);
  
  -- Single-driven assignments
  monrtqyzu <= '0';
end le;

entity maadsdztc is
  port (f : inout severity_level; wubnwr : inout real);
end maadsdztc;

library ieee;
use ieee.std_logic_1164.all;

architecture vaynn of maadsdztc is
  signal vywwkcp : string(5 downto 3);
  signal nwunthb : std_logic_vector(2 downto 2);
  signal pwvlouodc : bit;
begin
  dvcdibjfw : entity work.bok
    port map (monrtqyzu => pwvlouodc);
  pxseuiednw : entity work.rtebnlqp
    port map (udfsjx => nwunthb, llwfpm => vywwkcp);
  
  -- Single-driven assignments
  wubnwr <= wubnwr;
  f <= FAILURE;
  
  -- Multi-driven assignments
  nwunthb <= (others => 'W');
  nwunthb <= nwunthb;
  nwunthb <= nwunthb;
  nwunthb <= nwunthb;
end vaynn;



-- Seed after: 15728596639507457027,7483803100266808925
