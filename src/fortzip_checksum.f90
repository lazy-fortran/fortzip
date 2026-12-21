module fortzip_checksum
    !! CRC-32 (ISO 3309, as in gzip and PNG) and Adler-32 (RFC 1950).
    use iso_fortran_env, only: int8, int32, int64
    implicit none
    private
    public :: crc32, adler32

    ! The CRC-32 remainders of the 256 bytes (reflected polynomial EDB88320),
    ! a constant so that threads may share it.
    integer(int64), parameter :: crc_table(0:255) = [ &
        int(z'00000000', int64), int(z'77073096', int64), int(z'EE0E612C', int64), int(z'990951BA', int64), &
        int(z'076DC419', int64), int(z'706AF48F', int64), int(z'E963A535', int64), int(z'9E6495A3', int64), &
        int(z'0EDB8832', int64), int(z'79DCB8A4', int64), int(z'E0D5E91E', int64), int(z'97D2D988', int64), &
        int(z'09B64C2B', int64), int(z'7EB17CBD', int64), int(z'E7B82D07', int64), int(z'90BF1D91', int64), &
        int(z'1DB71064', int64), int(z'6AB020F2', int64), int(z'F3B97148', int64), int(z'84BE41DE', int64), &
        int(z'1ADAD47D', int64), int(z'6DDDE4EB', int64), int(z'F4D4B551', int64), int(z'83D385C7', int64), &
        int(z'136C9856', int64), int(z'646BA8C0', int64), int(z'FD62F97A', int64), int(z'8A65C9EC', int64), &
        int(z'14015C4F', int64), int(z'63066CD9', int64), int(z'FA0F3D63', int64), int(z'8D080DF5', int64), &
        int(z'3B6E20C8', int64), int(z'4C69105E', int64), int(z'D56041E4', int64), int(z'A2677172', int64), &
        int(z'3C03E4D1', int64), int(z'4B04D447', int64), int(z'D20D85FD', int64), int(z'A50AB56B', int64), &
        int(z'35B5A8FA', int64), int(z'42B2986C', int64), int(z'DBBBC9D6', int64), int(z'ACBCF940', int64), &
        int(z'32D86CE3', int64), int(z'45DF5C75', int64), int(z'DCD60DCF', int64), int(z'ABD13D59', int64), &
        int(z'26D930AC', int64), int(z'51DE003A', int64), int(z'C8D75180', int64), int(z'BFD06116', int64), &
        int(z'21B4F4B5', int64), int(z'56B3C423', int64), int(z'CFBA9599', int64), int(z'B8BDA50F', int64), &
        int(z'2802B89E', int64), int(z'5F058808', int64), int(z'C60CD9B2', int64), int(z'B10BE924', int64), &
        int(z'2F6F7C87', int64), int(z'58684C11', int64), int(z'C1611DAB', int64), int(z'B6662D3D', int64), &
        int(z'76DC4190', int64), int(z'01DB7106', int64), int(z'98D220BC', int64), int(z'EFD5102A', int64), &
        int(z'71B18589', int64), int(z'06B6B51F', int64), int(z'9FBFE4A5', int64), int(z'E8B8D433', int64), &
        int(z'7807C9A2', int64), int(z'0F00F934', int64), int(z'9609A88E', int64), int(z'E10E9818', int64), &
        int(z'7F6A0DBB', int64), int(z'086D3D2D', int64), int(z'91646C97', int64), int(z'E6635C01', int64), &
        int(z'6B6B51F4', int64), int(z'1C6C6162', int64), int(z'856530D8', int64), int(z'F262004E', int64), &
        int(z'6C0695ED', int64), int(z'1B01A57B', int64), int(z'8208F4C1', int64), int(z'F50FC457', int64), &
        int(z'65B0D9C6', int64), int(z'12B7E950', int64), int(z'8BBEB8EA', int64), int(z'FCB9887C', int64), &
        int(z'62DD1DDF', int64), int(z'15DA2D49', int64), int(z'8CD37CF3', int64), int(z'FBD44C65', int64), &
        int(z'4DB26158', int64), int(z'3AB551CE', int64), int(z'A3BC0074', int64), int(z'D4BB30E2', int64), &
        int(z'4ADFA541', int64), int(z'3DD895D7', int64), int(z'A4D1C46D', int64), int(z'D3D6F4FB', int64), &
        int(z'4369E96A', int64), int(z'346ED9FC', int64), int(z'AD678846', int64), int(z'DA60B8D0', int64), &
        int(z'44042D73', int64), int(z'33031DE5', int64), int(z'AA0A4C5F', int64), int(z'DD0D7CC9', int64), &
        int(z'5005713C', int64), int(z'270241AA', int64), int(z'BE0B1010', int64), int(z'C90C2086', int64), &
        int(z'5768B525', int64), int(z'206F85B3', int64), int(z'B966D409', int64), int(z'CE61E49F', int64), &
        int(z'5EDEF90E', int64), int(z'29D9C998', int64), int(z'B0D09822', int64), int(z'C7D7A8B4', int64), &
        int(z'59B33D17', int64), int(z'2EB40D81', int64), int(z'B7BD5C3B', int64), int(z'C0BA6CAD', int64), &
        int(z'EDB88320', int64), int(z'9ABFB3B6', int64), int(z'03B6E20C', int64), int(z'74B1D29A', int64), &
        int(z'EAD54739', int64), int(z'9DD277AF', int64), int(z'04DB2615', int64), int(z'73DC1683', int64), &
        int(z'E3630B12', int64), int(z'94643B84', int64), int(z'0D6D6A3E', int64), int(z'7A6A5AA8', int64), &
        int(z'E40ECF0B', int64), int(z'9309FF9D', int64), int(z'0A00AE27', int64), int(z'7D079EB1', int64), &
        int(z'F00F9344', int64), int(z'8708A3D2', int64), int(z'1E01F268', int64), int(z'6906C2FE', int64), &
        int(z'F762575D', int64), int(z'806567CB', int64), int(z'196C3671', int64), int(z'6E6B06E7', int64), &
        int(z'FED41B76', int64), int(z'89D32BE0', int64), int(z'10DA7A5A', int64), int(z'67DD4ACC', int64), &
        int(z'F9B9DF6F', int64), int(z'8EBEEFF9', int64), int(z'17B7BE43', int64), int(z'60B08ED5', int64), &
        int(z'D6D6A3E8', int64), int(z'A1D1937E', int64), int(z'38D8C2C4', int64), int(z'4FDFF252', int64), &
        int(z'D1BB67F1', int64), int(z'A6BC5767', int64), int(z'3FB506DD', int64), int(z'48B2364B', int64), &
        int(z'D80D2BDA', int64), int(z'AF0A1B4C', int64), int(z'36034AF6', int64), int(z'41047A60', int64), &
        int(z'DF60EFC3', int64), int(z'A867DF55', int64), int(z'316E8EEF', int64), int(z'4669BE79', int64), &
        int(z'CB61B38C', int64), int(z'BC66831A', int64), int(z'256FD2A0', int64), int(z'5268E236', int64), &
        int(z'CC0C7795', int64), int(z'BB0B4703', int64), int(z'220216B9', int64), int(z'5505262F', int64), &
        int(z'C5BA3BBE', int64), int(z'B2BD0B28', int64), int(z'2BB45A92', int64), int(z'5CB36A04', int64), &
        int(z'C2D7FFA7', int64), int(z'B5D0CF31', int64), int(z'2CD99E8B', int64), int(z'5BDEAE1D', int64), &
        int(z'9B64C2B0', int64), int(z'EC63F226', int64), int(z'756AA39C', int64), int(z'026D930A', int64), &
        int(z'9C0906A9', int64), int(z'EB0E363F', int64), int(z'72076785', int64), int(z'05005713', int64), &
        int(z'95BF4A82', int64), int(z'E2B87A14', int64), int(z'7BB12BAE', int64), int(z'0CB61B38', int64), &
        int(z'92D28E9B', int64), int(z'E5D5BE0D', int64), int(z'7CDCEFB7', int64), int(z'0BDBDF21', int64), &
        int(z'86D3D2D4', int64), int(z'F1D4E242', int64), int(z'68DDB3F8', int64), int(z'1FDA836E', int64), &
        int(z'81BE16CD', int64), int(z'F6B9265B', int64), int(z'6FB077E1', int64), int(z'18B74777', int64), &
        int(z'88085AE6', int64), int(z'FF0F6A70', int64), int(z'66063BCA', int64), int(z'11010B5C', int64), &
        int(z'8F659EFF', int64), int(z'F862AE69', int64), int(z'616BFFD3', int64), int(z'166CCF45', int64), &
        int(z'A00AE278', int64), int(z'D70DD2EE', int64), int(z'4E048354', int64), int(z'3903B3C2', int64), &
        int(z'A7672661', int64), int(z'D06016F7', int64), int(z'4969474D', int64), int(z'3E6E77DB', int64), &
        int(z'AED16A4A', int64), int(z'D9D65ADC', int64), int(z'40DF0B66', int64), int(z'37D83BF0', int64), &
        int(z'A9BCAE53', int64), int(z'DEBB9EC5', int64), int(z'47B2CF7F', int64), int(z'30B5FFE9', int64), &
        int(z'BDBDF21C', int64), int(z'CABAC28A', int64), int(z'53B39330', int64), int(z'24B4A3A6', int64), &
        int(z'BAD03605', int64), int(z'CDD70693', int64), int(z'54DE5729', int64), int(z'23D967BF', int64), &
        int(z'B3667A2E', int64), int(z'C4614AB8', int64), int(z'5D681B02', int64), int(z'2A6F2B94', int64), &
        int(z'B40BBE37', int64), int(z'C30C8EA1', int64), int(z'5A05DF1B', int64), int(z'2D02EF8D', int64)]

contains

    integer(int32) function crc32(data, previous) result(crc)
        !! CRC-32 of data, continuing from `previous` (the CRC of the bytes before).
        integer(int8), intent(in) :: data(:)
        integer(int32), intent(in), optional :: previous
        integer(int64) :: c
        integer :: k
        c = 0
        if (present(previous)) c = iand(int(previous, int64), int(z'FFFFFFFF', int64))
        c = ieor(c, int(z'FFFFFFFF', int64))
        do k = 1, size(data)
            c = ieor(crc_table(iand(ieor(c, int(data(k), int64)), 255_int64)), ishft(c, -8))
        end do
        crc = to_int32(ieor(c, int(z'FFFFFFFF', int64)))
    end function crc32

    integer(int32) function adler32(data, previous) result(adler)
        !! Adler-32 of data, continuing from `previous` (1 for an empty prefix).
        integer(int8), intent(in) :: data(:)
        integer(int32), intent(in), optional :: previous
        integer, parameter :: BASE = 65521, NMAX = 5552
        integer(int64) :: a, b, start
        integer :: k, last
        start = 1
        if (present(previous)) start = iand(int(previous, int64), int(z'FFFFFFFF', int64))
        a = iand(start, 65535_int64)
        b = ishft(start, -16)
        k = 1
        ! Sums stay below 2**63 for NMAX bytes before the modulo is needed.
        do while (k <= size(data))
            last = min(size(data), k + NMAX - 1)
            do while (k <= last)
                a = a + iand(int(data(k), int64), 255_int64)
                b = b + a
                k = k + 1
            end do
            a = modulo(a, int(BASE, int64))
            b = modulo(b, int(BASE, int64))
        end do
        adler = to_int32(ior(ishft(b, 16), a))
    end function adler32

    pure integer(int32) function to_int32(v)
        !! The low 32 bits of v as a signed int32 (two's complement).
        integer(int64), intent(in) :: v
        integer(int64) :: w
        w = iand(v, int(z'FFFFFFFF', int64))
        if (w >= 2_int64**31) w = w - 2_int64**32
        to_int32 = int(w, int32)
    end function to_int32

end module fortzip_checksum
