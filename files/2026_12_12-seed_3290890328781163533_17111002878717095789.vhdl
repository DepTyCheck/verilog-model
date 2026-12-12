-- Seed: 3290890328781163533,17111002878717095789

entity rdsgtvnsy is
  port (smkethn : in time; urnwynfyo : buffer time; jzxnfotyf : out real);
end rdsgtvnsy;

architecture k of rdsgtvnsy is
  
begin
  -- Single-driven assignments
  jzxnfotyf <= jzxnfotyf;
  urnwynfyo <= urnwynfyo;
end k;

entity mj is
  port (sa : out time_vector(4 downto 2); hgrgk : buffer character; cegylbxt : buffer time);
end mj;

architecture h of mj is
  signal vchbxfaoy : real;
  signal i : real;
  signal ymiaw : time;
  signal neku : real;
  signal op : real;
  signal plrtldta : time;
  signal quzughwviu : time;
begin
  eiayejhmz : entity work.rdsgtvnsy
    port map (smkethn => quzughwviu, urnwynfyo => plrtldta, jzxnfotyf => op);
  ghzvsh : entity work.rdsgtvnsy
    port map (smkethn => quzughwviu, urnwynfyo => cegylbxt, jzxnfotyf => neku);
  wy : entity work.rdsgtvnsy
    port map (smkethn => ymiaw, urnwynfyo => quzughwviu, jzxnfotyf => i);
  coixd : entity work.rdsgtvnsy
    port map (smkethn => ymiaw, urnwynfyo => ymiaw, jzxnfotyf => vchbxfaoy);
  
  -- Single-driven assignments
  hgrgk <= 'd';
  sa <= (4 min, 16#5573D.9# us, 16#97# ns);
end h;



-- Seed after: 17236376850373163478,17111002878717095789
