-- Seed: 17926290259037464128,7238686350823622105

entity ybmn is
  port (medojlja : in time; kawqqlqevy : out boolean_vector(4 to 2));
end ybmn;

architecture q of ybmn is
  
begin
  
end q;

entity g is
  port (mpansck : inout string(1 downto 5); chgt : linkage integer; nnxcvwya : in character; ayglb : linkage bit);
end g;

architecture j of g is
  signal wrsac : boolean_vector(4 to 2);
  signal yhhqehhy : time;
  signal cvjzgou : boolean_vector(4 to 2);
  signal vbh : time;
  signal h : boolean_vector(4 to 2);
  signal kwtarcs : time;
  signal kahphronqn : boolean_vector(4 to 2);
  signal uhkkocwvz : time;
begin
  ypyqujfsk : entity work.ybmn
    port map (medojlja => uhkkocwvz, kawqqlqevy => kahphronqn);
  waujadoub : entity work.ybmn
    port map (medojlja => kwtarcs, kawqqlqevy => h);
  xxaq : entity work.ybmn
    port map (medojlja => vbh, kawqqlqevy => cvjzgou);
  hvrffscfu : entity work.ybmn
    port map (medojlja => yhhqehhy, kawqqlqevy => wrsac);
  
  -- Single-driven assignments
  kwtarcs <= uhkkocwvz;
  yhhqehhy <= 4 sec;
  uhkkocwvz <= 03 ps;
  mpansck <= (others => ' ');
  vbh <= 8#5_0.265# fs;
end j;



-- Seed after: 3192497828432091549,7238686350823622105
